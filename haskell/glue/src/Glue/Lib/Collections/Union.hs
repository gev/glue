module Glue.Lib.Collections.Union where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet, wrapSet)

union :: IR Eval
union = NativeFunc unionImpl

unionImpl :: IR Eval -> Eval (IR Eval)
unionImpl elements = pure $ NativeFunc (unionWith elements)

unionWith :: IR Eval -> IR Eval -> Eval (IR Eval)
unionWith elements collection =
    withSet elements $ \incoming ->
        withSet collection $ \target ->
            pure $ wrapSet $ HS.union target incoming
