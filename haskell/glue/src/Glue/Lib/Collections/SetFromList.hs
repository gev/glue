module Glue.Lib.Collections.SetFromList where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (wrapSet, invalid)

setFromList :: IR Eval
setFromList = NativeFunc setFromListImpl

setFromListImpl :: IR Eval -> Eval (IR Eval)
setFromListImpl (List xs) = pure $ wrapSet $ HS.fromList xs
setFromListImpl _ = invalid ["list of set elements"]
