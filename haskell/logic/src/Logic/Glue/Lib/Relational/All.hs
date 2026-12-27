module Logic.Glue.Lib.Relational.All (allGoals) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (withTerms)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectGoals, wrap)
import Logic.Relational.Goal (GoalExpr (..))

-- | Accept goal expressions variadically, without requiring an outer Glue list.
allGoals :: GlueIR
allGoals = Special $ \rawGoals -> withTerms rawGoals do
    evaluatedGoals <- mapM eval rawGoals
    goals <- expectGoals "conjunction" (List evaluatedGoals)
    pure $ wrap $ GoalValue (ConjunctionExpr goals)
