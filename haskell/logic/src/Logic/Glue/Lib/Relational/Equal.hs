module Logic.Glue.Lib.Relational.Equal (equal) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectTerm, wrap)
import Logic.Relational.Goal (GoalExpr (..))

equal :: GlueIR
equal = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of equal" left
    rightTerm <- expectTerm "right side of equal" right
    pure $ wrap $ GoalValue (EqualExpr leftTerm rightTerm)
