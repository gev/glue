module Glue.Lib.Data.Merge where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap, wrapMap)

merge :: IR Eval
merge = NativeFunc mergeImpl

mergeImpl :: IR Eval -> Eval (IR Eval)
mergeImpl entries = pure $ NativeFunc (mergeWith entries)

mergeWith :: IR Eval -> IR Eval -> Eval (IR Eval)
mergeWith Void value = pure value
mergeWith value Void = pure value
mergeWith (Object incoming) (Object target) = pure $ Object (incoming <> target)
mergeWith entries collection =
    withMap entries $ \incoming ->
        withMap collection $ \target ->
            pure $ wrapMap $ HM.union incoming target
