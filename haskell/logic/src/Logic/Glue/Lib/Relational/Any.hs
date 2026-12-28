module Logic.Glue.Lib.Relational.Any (anyGoal) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (evalGoal, withTerms)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectGoals, wrap)
import Logic.Relational.Goal (GoalExpr (..))

-- | Accept alternative goal expressions variadically, without an outer list.
anyGoal :: GlueIR
anyGoal = Special $ \rawGoals -> withTerms rawGoals do
    evaluatedGoals <- mapM evalGoal rawGoals
    goals <- expectGoals "disjunction" (List evaluatedGoals)
    pure $ wrap $ GoalValue (DisjunctionExpr goals)
