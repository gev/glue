-- | Scope term shorthand, then let Glue evaluate ordinary functions and goals.
module Logic.Glue.Lib.Relational.Syntax (withTerms, solveWith, readTerm, binaryGoal, evalGoal) where

import Control.Monad (foldM)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Env qualified as Env
import Glue.Eval (Eval, apply, eval, getEnv, putEnv)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Atom (atom)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), bad, expectTerm, wrap)
import Logic.Glue.Lib.Relational.Var (var)
import Logic.Glue.Types (evalAnswer)
import Logic.Relational.Goal (GoalExpr)
import Logic.Relational.Term (TermRef (..))

-- Glue treats (name) as a reference. In goal position a zero-argument
-- special form can also build a goal, e.g. the empty conjunction.
evalGoal :: GlueIR -> Eval GlueIR
evalGoal form = do
    value <- eval form
    case (form, value) of
        (List [Symbol _], Special build) -> build []
        _ -> pure value

-- Keep Glue's original goal-first solve, including partial application.
-- Projection-first queries use the same solver with an implicit all.
solveWith :: GlueIR -> GlueIR
solveWith solve = Special $ \case
    output : goals@(_ : _) | isOutput output ->
        query (output : goals) $ do
            condition <- eval (List (Symbol "all" : goals))
            values <- project output
            apply solve [condition, values]
    args -> apply finish args
  where
    finish = NativeFunc $ \goal -> pure $ NativeFunc $ \projection ->
        apply solve [goal, projection] >>= evalAnswer

    query forms action = do
        outer <- getEnv
        putEnv (Env.pushFrame outer)
        result <- withTerms forms action
        putEnv outer
        evalAnswer result

    isOutput output@List{} = projection output
    isOutput output@Object{} = projection output
    isOutput _ = False

    projection (Object fields) = all projection fields
    projection (List xs) = all projection xs
    projection (Symbol name) = isVariable name
    projection _ = False
    project (Object fields) = Object <$> traverse project fields
    project (List xs) = List <$> mapM project xs
    project value = eval value

-- Parse patterns in a full call. Preserve partial application for existing
-- Glue functions that pass already evaluated terms to a goal constructor.
binaryGoal :: Text -> (TermRef -> TermRef -> GoalExpr) -> GlueIR
binaryGoal name build = Special $ \args -> withTerms args $ case args of
    [left, right] -> do
        a <- readTerm ("left side of " <> name) left
        b <- readTerm ("right side of " <> name) right
        pure (goal a b)
    _ -> apply curried args
  where
    goal a b = wrap (GoalValue (build a b))
    curried = NativeFunc $ \a -> pure $ NativeFunc $ \b ->
        goal <$> expectTerm name a <*> expectTerm name b

-- Decode list patterns before Glue treats the first element as a function.
-- Ordinary calls, including the explicit (# ...) constructor, still evaluate.
readTerm :: Text -> GlueIR -> Eval TermRef
readTerm label expr@(List items)
    | (heads, Symbol "|" : rest) <- break isBar items = case (heads, rest) of
        (_ : _, [tailExpr]) -> do
            prefix <- mapM (readTerm label) heads
            suffix <- readTerm label tailExpr
            pure (foldr ConsRef suffix prefix)
        _ -> bad ["one or more heads and a single tail after |"] expr
    | startsWithVariable expr = ListRef <$> mapM (readTerm label) items
  where
    startsWithVariable (List (Symbol name : _)) = isVariable name || name == "_"
    startsWithVariable (List (first : _)) = startsWithVariable first
    startsWithVariable _ = False
readTerm label expr = eval expr >>= expectTerm label

isBar :: GlueIR -> Bool
isBar (Symbol "|") = True
isBar _ = False

isVariable :: Text -> Bool
isVariable name = T.isPrefixOf "?" name && T.length name > 1

-- Named terms live in the current Glue frame, so ordinary closures can
-- capture them. Atom shorthand is temporary and never becomes a definition.
withTerms :: [GlueIR] -> Eval GlueIR -> Eval GlueIR
withTerms forms action = do
    outer <- getEnv
    let unbound name = case Env.lookupVar name outer of
            Right _ -> False
            Left _ -> True
        free = Set.filter unbound (Set.unions (map names forms))
        (variables, atoms) = Set.partition isVariable free
    scope <- foldM bindVariable outer variables
    local <- foldM bindAtom (Env.pushFrame scope) atoms
    local' <- foldM bindSymbol local (Set.toList (Set.unions (map names forms)))
    putEnv local'
    result <- action
    putEnv scope
    pure result
  where
    bindVariable env name = do
        value <- apply var [String (T.drop 1 name)]
        pure (Env.defineVar name value env)
    bindAtom env name = do
        value <- apply atom [String name]
        pure (Env.defineVar name value env)

    -- A quoted Glue atom definition is also usable as a logical term.
    bindSymbol env name = case Env.lookupVar name env of
        Right (Symbol value) ->
            pure $ Env.defineVar name (wrap (TermValue (ValueRef value))) env
        _ -> pure env

    names (Object fields) = foldMap names fields
    names (Symbol "|") = Set.empty
    names (Symbol name) = Set.singleton name
    names (List (Symbol "quote" : _)) = Set.empty
    names (List (Symbol "solve" : _)) = Set.empty
    names (List (Symbol "def" : _)) = Set.empty
    names (List xs) | any isBar xs = foldMap names xs
    names (List (Symbol op : args)) | not (isVariable op) = Set.unions (map names args)
    names (List xs) = Set.unions (map names xs)
    names _ = Set.empty
