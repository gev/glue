module Glue.Lib.Collections.Elements where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSet)

elements :: IR Eval
elements = NativeFunc elementsImpl

elementsImpl :: IR Eval -> Eval (IR Eval)
elementsImpl collection = withSet collection $ pure . List . HS.toList
