module Glue.Lib.Collections.Subset where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet)

subset :: IR Eval
subset = NativeFunc subsetImpl

subsetImpl :: IR Eval -> Eval (IR Eval)
subsetImpl collection = pure $ NativeFunc (subsetWith collection)

subsetWith :: IR Eval -> IR Eval -> Eval (IR Eval)
subsetWith left right =
    withSet left $ \leftSet ->
        withSet right $ \rightSet ->
            pure $ Bool $ HS.isSubsetOf leftSet rightSet
