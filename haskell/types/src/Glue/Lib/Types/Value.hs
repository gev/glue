module Glue.Lib.Types.Value where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval, apply, throwError)
import Glue.Eval.Exception (runtimeException)
import Glue.IR (IR (..), extractValue, hostValue)

type Expr = IR Eval

-- Preserve scalar identity through aliases and record fields. Consumers can
-- inspect the representation without evaluating arbitrary user predicates.
data Scalar = SInteger | SFloat | SString | SBool | SSymbol
    deriving stock (Eq, Show)

scalarOf :: Expr -> Maybe Scalar
scalarOf = \case
    Integer{} -> Just SInteger
    Float{} -> Just SFloat
    String{} -> Just SString
    Bool{} -> Just SBool
    Symbol{} -> Just SSymbol
    _ -> Nothing

data Schema
    = Scalar Scalar
    | Choices [Expr]
    | ListOf Schema
    | Record (Map Text Schema)
    | Constant Bool
    | AnyObject
    | Predicate Expr
    | Union Schema Schema
    | Intersection Schema Schema
    | Difference Schema Schema

wrap :: Schema -> Expr
wrap = NativeValue . hostValue

failure :: Text -> Eval a
failure = throwError . runtimeException "type-error" . String

schemaOf :: Expr -> Eval Schema
schemaOf (NativeValue value) | Just schema <- extractValue value = pure schema
schemaOf f@NativeFunc{} = pure (Predicate f)
schemaOf f@Closure{} = pure (Predicate f)
schemaOf _ = failure "Expected a type or predicate"

-- apply evaluates its arguments. Keep symbols and lists as data.
testPredicate :: Expr -> Expr -> Eval Bool
testPredicate predicate value = do
    let asData = Special \_ -> pure value
    apply predicate [List [asData, Void]] >>= \case
        Bool result -> pure result
        _ -> failure "Expected a boolean result from predicate"

accepts :: Schema -> Expr -> Eval Bool
accepts (Scalar kind) x = pure (scalarOf x == Just kind)
accepts (Choices xs) x = pure (x `elem` xs)
accepts (ListOf element) (List xs) = andM (map (accepts element) xs)
accepts ListOf{} _ = pure False
accepts (Record fields) (Object props)
    | Map.keysSet fields == Map.keysSet props = do
        let checks = Map.intersectionWith accepts fields props
        andM (Map.elems checks)
accepts Record{} _ = pure False
accepts (Constant result) _ = pure result
accepts AnyObject Object{} = pure True
accepts AnyObject _ = pure False
accepts (Predicate f) x = testPredicate f x
accepts (Union a b) x = do
    ok <- accepts a x
    if ok then pure True else accepts b x
accepts (Intersection a b) x = andM [accepts a x, accepts b x]
accepts (Difference a b) x = andM [accepts a x, not <$> accepts b x]

andM :: [Eval Bool] -> Eval Bool
andM [] = pure True
andM (check : rest) = do
    ok <- check
    if ok then andM rest else pure False

binary :: (Schema -> Schema -> Schema) -> Expr -> Eval Expr
binary op left = do
    a <- schemaOf left
    pure $ NativeFunc \right -> do
        b <- schemaOf right
        pure (wrap (op a b))
