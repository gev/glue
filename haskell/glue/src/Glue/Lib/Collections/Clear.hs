module Glue.Lib.Collections.Clear where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared, wrapMap, wrapSet)

clear :: IR Eval
clear = NativeFunc clearImpl

clearImpl :: IR Eval -> Eval (IR Eval)
clearImpl = shared (const $ pure $ wrapMap HM.empty) (const $ pure $ wrapSet HS.empty)
