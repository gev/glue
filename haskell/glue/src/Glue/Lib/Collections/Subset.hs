module Glue.Lib.Collections.Subset where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet)

subset :: IR Eval
subset = NativeFunc subsetImpl

subsetImpl :: IR Eval -> Eval (IR Eval)
subsetImpl candidate = pure $ NativeFunc (subsetWith candidate)

subsetWith :: IR Eval -> IR Eval -> Eval (IR Eval)
subsetWith candidate collection =
    withSet candidate $ \incoming ->
        withSet collection $ \target ->
            pure $ Bool $ HS.isSubsetOf incoming target
