module Glue.Lib.Data.Size where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared)

size :: IR Eval
size = NativeFunc sizeImpl

sizeImpl :: IR Eval -> Eval (IR Eval)
sizeImpl Void = pure $ Integer 0
sizeImpl (Object fields) = pure $ Integer $ length fields
sizeImpl collection = shared (pure . Integer . HM.size) (pure . Integer . HS.size) collection
