module Glue.Lib.Collections.Difference where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet, wrapSet)

difference :: IR Eval
difference = NativeFunc differenceImpl

differenceImpl :: IR Eval -> Eval (IR Eval)
differenceImpl exclusions = pure $ NativeFunc (differenceWith exclusions)

differenceWith :: IR Eval -> IR Eval -> Eval (IR Eval)
differenceWith exclusions collection =
    withSet exclusions $ \incoming ->
        withSet collection $ \target ->
            pure $ wrapSet $ HS.difference target incoming
