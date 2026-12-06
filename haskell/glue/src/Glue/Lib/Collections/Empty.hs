module Glue.Lib.Collections.Empty where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared)

empty :: IR Eval
empty = NativeFunc emptyImpl

emptyImpl :: IR Eval -> Eval (IR Eval)
emptyImpl = shared (pure . Bool . HM.null) (pure . Bool . HS.null)
