module Glue.Lib.SQL.Function (
    lookupFunction, expand, argument, symbolic, termOf, withReferences,
) where

import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Env (lookupVar)
import Glue.Eval (Eval, getEnv, putEnv)
import Glue.IR (IR (..), extractValue, hostValue)
import Glue.Lib.SQL.Term
import Glue.Lib.SQL.Value (failure)
import Glue.Lib.SQL.Variable
import Glue.Lib.Types.Value (Expr)

lookupFunction :: Text -> Eval Expr
lookupFunction name = do
    env <- getEnv
    case lookupVar name env of
        Right closure@Closure{} -> pure closure
        _ -> failure ("Unsupported SQL expression or arity: " <> name)

-- Interpret a single expression in its definition environment. SQL arguments
-- are bound as data, so captured names cannot resolve to columns by accident.
expand :: (Expr -> Eval Term) -> Expr -> [Expr] -> Eval Term
expand compile (Closure names [body] captured) args = do
    unless (length names == length args) do
        failure "Wrong number of arguments to SQL function"
    outer <- getEnv
    let bindings = Map.fromList (zip names args)
    putEnv (bindings : captured)
    result <- compile body
    putEnv outer
    pure result
expand _ Closure{} _ = failure "SQL functions require a single expression"
expand _ _ _ = failure "Expected a Glue function"

symbolic :: Term -> Expr
symbolic = NativeValue . hostValue

termOf :: Expr -> Maybe Term
termOf (NativeValue value) = extractValue value
termOf _ = Nothing

-- A whole alias is a record of symbolic columns. Glue can read its dotted
-- fields in an ordinary closure using the same rules as for concrete rows.
argument :: Scope -> (Expr -> Eval Term) -> Expr -> Eval Expr
argument scope compile = \case
    Symbol alias | Just fields <- Map.lookup alias scope.sources ->
        Object <$> Map.traverseWithKey (readColumn alias) fields
    Object fields -> Object <$> traverse (argument scope compile) fields
    Void -> pure Void
    form@(Symbol name) -> do
        ref <- if Map.null scope.sources then pure Nothing else resolve scope form
        case ref of
            Just col -> pure (symbolic (columnTerm col))
            Nothing -> capturedArgument compile name
    form -> symbolic <$> compile form
  where
    readColumn alias name _ = do
        ref <- column scope alias name
        pure (symbolic (columnTerm ref))

capturedArgument :: (Expr -> Eval Term) -> Text -> Eval Expr
capturedArgument compile name = do
    env <- getEnv
    case lookupVar name env of
        Right row@Object{} -> pure row
        Right Void -> pure Void
        _ -> symbolic <$> compile (Symbol name)

-- Instantiate type families through Glue itself. Replace only query
-- references, leaving quoted data and the type constructors untouched.
withReferences :: Scope -> (Expr -> Eval Term) -> Expr -> Eval Expr
withReferences scope compile target = case target of
    List{} -> go target
    _ -> pure target
  where
    go quoted@(List (Symbol "quote" : _)) = pure quoted
    go form@(List (Symbol op : _)) | op `elem` ["+", "-", "*"] =
        symbolic <$> compile form
    go (List (op : args)) = do
        bound <- traverse go args
        pure (List (op : bound))
    go (Object fields) = Object <$> traverse go fields
    go form | Map.null scope.sources = pure form
    go form = resolve scope form >>= \case
        Nothing -> pure form
        Just ref -> pure (symbolic (columnTerm ref))
