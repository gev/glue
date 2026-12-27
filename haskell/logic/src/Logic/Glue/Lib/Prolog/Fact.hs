module Logic.Glue.Lib.Prolog.Fact (fact) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodePredicate)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectPredicate, wrap)
import Logic.Prolog.Clause qualified as Clause

-- | Assert a fact from a relation name and raw terms, or a predicate value.
fact :: GlueIR
fact = Special $ \case
    [expression@(List _)] -> do
        value <- eval expression
        predicateValue <- expectPredicate "fact head" value
        pure $ wrap $ LogicClauseValue (Clause.fact predicateValue)
    args -> do
        predicateValue <- decodePredicate args
        pure $ wrap $ LogicClauseValue (Clause.fact predicateValue)
