module Logic.Glue.Lib.Relational.Different (different) where

import Glue.Eval (apply)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (termSyntax, withTerms)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectTerm, wrap)
import Logic.Relational.Goal (GoalExpr (..))

different :: GlueIR
different = Special $ \args -> withTerms args (apply legacy (map termSyntax args))

legacy :: GlueIR
legacy = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of different" left
    rightTerm <- expectTerm "right side of different" right
    pure $ wrap $ GoalValue (DifferentExpr leftTerm rightTerm)
