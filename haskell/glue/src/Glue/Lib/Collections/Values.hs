module Glue.Lib.Collections.Values where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap)

values :: IR Eval
values = NativeFunc valuesImpl

valuesImpl :: IR Eval -> Eval (IR Eval)
valuesImpl collection = withMap collection $ pure . List . HM.elems
