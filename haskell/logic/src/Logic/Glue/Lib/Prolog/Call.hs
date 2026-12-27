module Logic.Glue.Lib.Prolog.Call (call) where


import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectPredicate, wrap)
import Logic.Prolog.Goal (Goal (Call))

-- | Turn a predicate value into a goal that asks the resolver to prove it.
call :: GlueIR
call = NativeFunc $ \value -> do
    predicateValue <- expectPredicate "call argument" value
    pure $ wrap $ LogicGoalValue (Call predicateValue)
