module Glue.Lib.Collections.Union where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet, wrapSet)

union :: IR Eval
union = NativeFunc unionImpl

unionImpl :: IR Eval -> Eval (IR Eval)
unionImpl collection = pure $ NativeFunc (unionWith collection)

unionWith :: IR Eval -> IR Eval -> Eval (IR Eval)
unionWith left right =
    withSet left $ \leftSet ->
        withSet right $ \rightSet ->
            pure $ wrapSet $ HS.union leftSet rightSet
