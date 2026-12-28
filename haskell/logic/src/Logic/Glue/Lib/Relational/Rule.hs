-- | Compile grouped clauses to an ordinary Glue closure that builds goals.
module Logic.Glue.Lib.Relational.Rule (rule) where

import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Glue.Eval (Eval, apply, defineVarEval, eval)
import Glue.IR (IR (..))
import Glue.Lib.Builtin.Lambda (makeClosure)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), bad, expectGoal, expectTerm, wrap)
import Logic.Glue.Lib.Relational.Var (var)
import Logic.Relational.Goal (GoalExpr (..))
import Logic.Relational.Term (TermRef (..))

-- The same closure works as a direct goal and a delayed relation template.
-- Its parameters are actual Glue values. Pattern variables belong to a clause.
rule :: GlueIR
rule = Special $ \case
    Symbol name : first : rest -> do
        clause@(patterns, _) <- parseClause first
        others <- mapM parseClause rest
        let arity = length patterns
        unless (all ((== arity) . length . fst) others) $
            bad ["the same number of arguments in every clause"] (Symbol name)
        let params = ["arg" <> T.pack (show i) | i <- [1 .. arity]]
            build inputs = do
                args <- mapM (expectTerm name) inputs
                branches <- mapM (compileClause args) (clause : others)
                pure $ wrap $ GoalValue (DisjunctionExpr branches)
        closure <- makeClosure params [List (Special build : map Symbol params)]
        defineVarEval name closure
        pure Void
    args -> bad ["a relation name followed by one or more clauses"] (List args)
  where
    parseClause (List (List args : goals)) = pure (args, goals)
    parseClause expr = bad ["a clause starting with an argument list"] expr

compileClause :: [TermRef] -> ([GlueIR], [GlueIR]) -> Eval GoalExpr
compileClause inputs (patterns, goals) = do
    -- Do not capture a same-named variable from the caller or another clause.
    vars <- traverse newVariable (Map.fromSet id (foldMap names (patterns <> goals)))
    heads <- mapM (term vars) patterns
    body <- mapM (goal vars) goals
    pure (ConjunctionExpr (zipWith EqualExpr inputs heads <> body))
  where
    names (Symbol name) | T.isPrefixOf "?" name = Set.singleton name
    names (List items) = foldMap names items
    names _ = Set.empty
    newVariable name = apply var [String (T.drop 1 name)] >>= expectTerm "rule variable"

    term _ (Symbol "|") = bad ["a list tail inside a pattern"] (Symbol "|")
    term _ (Symbol "_") = newVariable "?_"
    term vars (Symbol name) = pure (Map.findWithDefault (ValueRef name) name vars)
    term _ (DottedSymbol name _) = pure (ValueRef name)
    term vars expr@(List items) = do
        let (prefix, rest) = break isBar items
        heads <- mapM (term vars) prefix
        case rest of
            [] -> pure (ListRef heads)
            [_, tailExpr] | not (null heads) -> do
                suffix <- term vars tailExpr
                pure (foldr ConsRef suffix heads)
            _ -> bad ["a list pattern with one term after |"] expr
    term _ expr = bad ["a variable, atom or list pattern"] expr
    isBar (Symbol "|") = True
    isBar _ = False

    goal vars (List (Symbol "all" : xs)) = ConjunctionExpr <$> mapM (goal vars) xs
    goal vars (List (Symbol "any" : xs)) = DisjunctionExpr <$> mapM (goal vars) xs
    goal vars (List (Symbol op : args)) = do
        terms <- mapM (term vars) args
        if elem op ["equal", "different", "all_different", "member", "permute"]
            then do
                binding <- eval (Symbol op)
                apply binding (map (wrap . TermValue) terms) >>= expectGoal op
            else pure (DelayExpr op terms)
    goal _ expr = bad ["a relation call in a rule"] expr
