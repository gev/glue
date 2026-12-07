module Glue.Lib.Collections.Add where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet, wrapSet)

add :: IR Eval
add = NativeFunc addImpl

addImpl :: IR Eval -> Eval (IR Eval)
addImpl value = pure $ NativeFunc (addWith value)

addWith :: IR Eval -> IR Eval -> Eval (IR Eval)
addWith value collection = withSet collection $ pure . wrapSet . HS.insert value
