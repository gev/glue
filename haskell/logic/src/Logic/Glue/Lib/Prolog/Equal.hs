module Logic.Glue.Lib.Prolog.Equal (equal) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodeTerm)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, wrap)
import Logic.Prolog.Goal qualified as Goal

-- | Build a unification goal from two raw logic terms.
equal :: GlueIR
equal = Special $ \case
    [left, right] -> do
        leftTerm <- decodeTerm left
        rightTerm <- decodeTerm right
        pure $ wrap $ LogicGoalValue (Goal.equal leftTerm rightTerm)
    args -> bad ["two logic terms"] (List args)
