module Logic.Glue.Lib.Prolog.Solve (solve) where

import Control.Monad ((>=>))
import Data.List (nub)
import Data.Text qualified as T
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodeTerm)
import Logic.Glue.Lib.Prolog.Types (GlueIR, answerObject, bad, expectGoal, expectProgram, expectTerm)
import Logic.Prolog.Goal (Goal)
import Logic.Prolog.Program (Program (..))
import Logic.Prolog.Solver qualified as Solver
import Logic.Prolog.Term (Term (Var))
import Logic.Prolog.Variable (Variable)

-- | Run a query with a list of source variables followed by goal forms.
-- Return the object directly for a single answer and a list for zero or
-- multiple answers. The earlier query syntax is also accepted.
solve :: GlueIR
solve = Special $ \case
    programExpr : List names : goalExprs
        | all isVariable names -> do
            programValue <- eval programExpr
            variables <- mapM (decodeTerm >=> projectVariable) names
            goals <- mapM (\expression -> eval expression >>= expectGoal "solve goal") goalExprs
            runQuery programValue goals variables
    [programExpr, goalsExpr, projectionExpr] -> do
        programValue <- eval programExpr
        goalsValue <- eval goalsExpr
        projectionValue <- eval projectionExpr
        goals <- case goalsValue of
            List values -> mapM (expectGoal "solve goals") values
            single -> (: []) <$> expectGoal "solve goal" single
        terms <- case projectionValue of
            List values -> mapM (expectTerm "solve projection") values
            single -> (: []) <$> expectTerm "solve projection" single
        variables <- mapM projectVariable terms
        runQuery programValue goals variables
    args -> bad ["program, variable list and goals"] (List args)
  where
    isVariable (Symbol name) = T.isPrefixOf "?" name && T.length name > 1
    isVariable _ = False

projectVariable :: Term symbol -> Eval Variable
projectVariable (Var variable) = pure variable
projectVariable _ = bad ["solve projection containing only variables"] (String "<non-variable logic term>")

runQuery :: GlueIR -> [Goal T.Text] -> [Variable] -> Eval GlueIR
runQuery programValue goals variables = do
    Program clauses <- expectProgram "solve program" programValue
    let substitutions = Solver.solve (Program clauses) goals
    answers <- mapM (eval . answerObject (nub variables)) substitutions
    pure $ case answers of
        [answer] -> answer
        _ -> List answers

