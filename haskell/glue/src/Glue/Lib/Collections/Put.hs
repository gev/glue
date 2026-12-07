module Glue.Lib.Collections.Put where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap, wrapMap)

put :: IR Eval
put = NativeFunc putImpl

putImpl :: IR Eval -> Eval (IR Eval)
putImpl key = pure $ NativeFunc (putWith key)

putWith :: IR Eval -> IR Eval -> Eval (IR Eval)
putWith key value = pure $ NativeFunc (putValue key value)

putValue :: IR Eval -> IR Eval -> IR Eval -> Eval (IR Eval)
putValue key value collection = withMap collection $ pure . wrapMap . HM.insert key value
