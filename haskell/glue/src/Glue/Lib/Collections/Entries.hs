module Glue.Lib.Collections.Entries where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap)

entries :: IR Eval
entries = NativeFunc entriesImpl

entriesImpl :: IR Eval -> Eval (IR Eval)
entriesImpl collection = withMap collection $ pure . List . fmap (\(key, value) -> List [key, value]) . HM.toList
