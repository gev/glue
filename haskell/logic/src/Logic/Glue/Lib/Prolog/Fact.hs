module Logic.Glue.Lib.Prolog.Fact (fact) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodePredicate)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), wrap)
import Logic.Prolog.Clause qualified as Clause

fact :: GlueIR
fact = Special $ \args -> do
    headPredicate <- decodePredicate args
    pure $ wrap $ LogicClauseValue (Clause.fact headPredicate)
