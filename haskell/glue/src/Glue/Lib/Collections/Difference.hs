module Glue.Lib.Collections.Difference where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet, wrapSet)

difference :: IR Eval
difference = NativeFunc differenceImpl

differenceImpl :: IR Eval -> Eval (IR Eval)
differenceImpl collection = pure $ NativeFunc (differenceWith collection)

differenceWith :: IR Eval -> IR Eval -> Eval (IR Eval)
differenceWith left right =
    withSet left $ \leftSet ->
        withSet right $ \rightSet ->
            pure $ wrapSet $ HS.difference leftSet rightSet
