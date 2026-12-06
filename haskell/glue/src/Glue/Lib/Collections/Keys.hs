module Glue.Lib.Collections.Keys where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap)

keys :: IR Eval
keys = NativeFunc keysImpl

keysImpl :: IR Eval -> Eval (IR Eval)
keysImpl collection = withMap collection $ pure . List . HM.keys
