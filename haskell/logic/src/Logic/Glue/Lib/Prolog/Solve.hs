module Logic.Glue.Lib.Prolog.Solve (solve) where

import Control.Monad ((>=>))
import Data.List (nub)
import Data.Set qualified as Set
import Data.Text qualified as T
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..))
import Logic.Glue.Types (evalAnswer)
import Logic.Glue.Lib.Prolog.Term (decodeGoal, decodeTerm)
import Logic.Glue.Lib.Prolog.Types (GlueIR, answerObject, bad, expectRelation)
import Logic.Prolog.Goal (Goal)
import Logic.Prolog.Goal qualified as Goal
import Logic.Prolog.Clause (Clause (..))
import Logic.Prolog.Predicate (Predicate (..))
import Logic.Prolog.Program (Program (..))
import Logic.Prolog.Solver qualified as Solver
import Logic.Prolog.Term (Term (Var))
import Logic.Prolog.Variable (Variable)

-- | Run a query with a list of source variables followed by goal forms.
-- Return the object directly for a single answer and a list for zero or
-- multiple answers.
solve :: GlueIR
solve = Special $ \case
    List names : goalExprs
        | all isVariable names -> do
            variables <- mapM (decodeTerm >=> projectVariable) names
            goals <- mapM decodeGoal goalExprs
            clauses <- reachableClauses goals
            runQueryClauses clauses goals variables
    args -> bad ["variable list and goals"] (List args)
  where
    isVariable (Symbol name) = T.isPrefixOf "?" name && T.length name > 1
    isVariable _ = False

projectVariable :: Term symbol -> Eval Variable
projectVariable (Var variable) = pure variable
projectVariable _ = bad ["solve projection containing only variables"] (String "<non-variable logic term>")

-- Resolve the relations reachable from the query, including recursive calls.
reachableClauses :: [Goal T.Text] -> Eval [Clause T.Text]
reachableClauses = go Set.empty
  where
    go _ [] = pure []
    go seen (Goal.Call (Predicate name _) : rest)
        | Set.member name seen = go seen rest
        | otherwise = do
            clauses <- eval (Symbol name) >>= expectRelation "solve relation"
            more <- go (Set.insert name seen) (concatMap clauseBody clauses <> rest)
            pure (clauses <> more)
    go seen (_ : rest) = go seen rest

runQueryClauses :: [Clause T.Text] -> [Goal T.Text] -> [Variable] -> Eval GlueIR
runQueryClauses clauses goals variables = do
    let substitutions = Solver.solve (Program clauses) goals
    answers <- mapM (evalAnswer . answerObject (nub variables)) substitutions
    pure $ case answers of
        [answer] -> answer
        _ -> List answers

