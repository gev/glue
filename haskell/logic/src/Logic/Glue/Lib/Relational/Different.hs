module Logic.Glue.Lib.Relational.Different (allDifferent, different) where

import Data.List (tails)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (binaryGoal, readTerm, withTerms)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), wrap)
import Logic.Relational.Goal (GoalExpr (..))

different :: GlueIR
different = binaryGoal "different" DifferentExpr

-- Evaluate each argument once, then constrain each unordered pair.
allDifferent :: GlueIR
allDifferent = Special $ \args -> withTerms args do
    terms <- mapM (readTerm "all_different") args
    let pairs = [DifferentExpr x y | x : rest <- tails terms, y <- rest]
    pure $ wrap $ GoalValue (ConjunctionExpr pairs)
