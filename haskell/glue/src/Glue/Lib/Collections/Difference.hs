module Glue.Lib.Collections.Difference where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSetOrVoid, wrapSet)

difference :: IR Eval
difference = NativeFunc differenceImpl

differenceImpl :: IR Eval -> Eval (IR Eval)
differenceImpl exclusions = pure $ NativeFunc (differenceWith exclusions)

differenceWith :: IR Eval -> IR Eval -> Eval (IR Eval)
differenceWith exclusions collection =
    withSetOrVoid exclusions $ \incoming ->
        withSetOrVoid collection $ \target ->
            pure $ wrapSet $ HS.difference target incoming
