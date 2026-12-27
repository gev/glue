module Logic.Glue.Lib.Prolog.Rule (rule) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodePredicate)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, expectGoal, wrap)
import Logic.Prolog.Clause qualified as Clause

-- | Construct a rule from a raw predicate head and a sequence of goals.
rule :: GlueIR
rule = Special $ \case
    List args : bodyExprs -> do
        headPredicate <- decodePredicate args
        body <- mapM (\expr -> eval expr >>= expectGoal "rule body") bodyExprs
        pure $ wrap $ LogicClauseValue (Clause.rule headPredicate body)
    args -> bad ["rule head and goals"] (List args)
