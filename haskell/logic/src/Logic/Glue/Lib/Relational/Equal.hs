module Logic.Glue.Lib.Relational.Equal (equal) where

import Logic.Glue.Lib.Relational.Syntax (binaryGoal)
import Logic.Glue.Lib.Relational.Types (GlueIR)
import Logic.Relational.Goal (GoalExpr (..))

equal :: GlueIR
equal = binaryGoal "equal" EqualExpr
