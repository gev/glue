module Glue.Lib.Collections.MapFromList where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (wrapMap, invalid)

mapFromList :: IR Eval
mapFromList = NativeFunc mapFromListImpl

mapFromListImpl :: IR Eval -> Eval (IR Eval)
mapFromListImpl (List xs) = wrapMap . HM.fromList <$> traverse entry xs
  where
    entry (List [key, value]) = pure (key, value)
    entry _ = invalid ["two-element key/value list"]
mapFromListImpl _ = invalid ["list of map entries"]
