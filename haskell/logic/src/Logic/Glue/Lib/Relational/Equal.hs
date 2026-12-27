module Logic.Glue.Lib.Relational.Equal (equal) where

import Glue.Eval (apply)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (termSyntax, withTerms)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), expectTerm, wrap)
import Logic.Relational.Goal (GoalExpr (..))

equal :: GlueIR
equal = Special $ \args -> withTerms args (apply legacy (map termSyntax args))

legacy :: GlueIR
legacy = NativeFunc $ \left -> pure $ NativeFunc $ \right -> do
    leftTerm <- expectTerm "left side of equal" left
    rightTerm <- expectTerm "right side of equal" right
    pure $ wrap $ GoalValue (EqualExpr leftTerm rightTerm)
