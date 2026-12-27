module Logic.Glue.Lib.Prolog.Predicate (predicate) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodePredicate)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), wrap)

-- | Build a predicate from its name and raw logic terms.
predicate :: GlueIR
predicate = Special $ \args -> wrap . LogicPredicateValue <$> decodePredicate args
