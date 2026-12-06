module Glue.Lib.Collections.Merge where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap, wrapMap)

merge :: IR Eval
merge = NativeFunc mergeImpl

mergeImpl :: IR Eval -> Eval (IR Eval)
mergeImpl collection = pure $ NativeFunc (mergeWith collection)

mergeWith :: IR Eval -> IR Eval -> Eval (IR Eval)
mergeWith left right =
    withMap left $ \leftMap ->
        withMap right $ \rightMap ->
            pure $ wrapMap $ HM.union rightMap leftMap
