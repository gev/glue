module Glue.Lib.Data.Get (get) where

import Glue.Eval (Eval)
import Glue.IR (IR (NativeFunc))
import Glue.Lib.Data.At (lookupAt)

get :: IR Eval
get = NativeFunc $ pure . NativeFunc . flip lookupAt
