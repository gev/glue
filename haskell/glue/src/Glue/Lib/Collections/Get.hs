module Glue.Lib.Collections.Get where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap)

get :: IR Eval
get = NativeFunc getImpl

getImpl :: IR Eval -> Eval (IR Eval)
getImpl key = pure $ NativeFunc (getWith key)

getWith :: IR Eval -> IR Eval -> Eval (IR Eval)
getWith key collection = withMap collection $ pure . HM.lookupDefault Void key
