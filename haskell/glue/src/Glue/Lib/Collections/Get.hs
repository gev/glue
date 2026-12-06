module Glue.Lib.Collections.Get where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withMap)

get :: IR Eval
get = NativeFunc getImpl

getImpl :: IR Eval -> Eval (IR Eval)
getImpl collection = pure $ NativeFunc (getWith collection)

getWith :: IR Eval -> IR Eval -> Eval (IR Eval)
getWith collection key = withMap collection $ pure . HM.lookupDefault Void key
