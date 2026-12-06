module Glue.Lib.Collections.Put where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap, wrapMap)

put :: IR Eval
put = NativeFunc putImpl

putImpl :: IR Eval -> Eval (IR Eval)
putImpl collection = pure $ NativeFunc (putWith collection)

putWith :: IR Eval -> IR Eval -> Eval (IR Eval)
putWith collection key = pure $ NativeFunc (putValue collection key)

putValue :: IR Eval -> IR Eval -> IR Eval -> Eval (IR Eval)
putValue collection key value = withMap collection $ pure . wrapMap . HM.insert key value
