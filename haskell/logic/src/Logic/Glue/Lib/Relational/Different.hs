module Logic.Glue.Lib.Relational.Different (different) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectTerm, wrap)
import Logic.Relational.Goal (GoalExpr (..))

different :: GlueIR
different = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of different" left
    rightTerm <- expectTerm "right side of different" right
    pure $ wrap $ GoalValue (DifferentExpr leftTerm rightTerm)
