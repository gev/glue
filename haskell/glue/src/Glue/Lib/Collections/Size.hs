module Glue.Lib.Collections.Size where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared)

size :: IR Eval
size = NativeFunc sizeImpl

sizeImpl :: IR Eval -> Eval (IR Eval)
sizeImpl = shared (pure . Integer . HM.size) (pure . Integer . HS.size)
