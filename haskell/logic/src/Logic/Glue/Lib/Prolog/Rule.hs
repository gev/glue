module Logic.Glue.Lib.Prolog.Rule (rule) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodePredicate)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, expectGoal, expectPredicate, wrap)
import Logic.Prolog.Clause qualified as Clause

-- | Construct a rule from a raw predicate head and a sequence of goals.
rule :: GlueIR
rule = Special $ \case
    headExpr : bodyExprs -> do
        headPredicate <- case headExpr of
            List (Symbol "predicate" : _) -> eval headExpr >>= expectPredicate "rule head"
            List args -> decodePredicate args
            _ -> bad ["rule head as a relation application"] headExpr
        body <- case bodyExprs of
            [listExpr@(List (Symbol "#" : _))] -> do
                value <- eval listExpr
                case value of
                    List values -> mapM (expectGoal "rule body") values
                    _ -> bad ["rule body as a list of goals"] value
            _ -> mapM (\expression -> eval expression >>= expectGoal "rule body") bodyExprs
        pure $ wrap $ LogicClauseValue (Clause.rule headPredicate body)
    [] -> bad ["rule head and goals"] (List [])
