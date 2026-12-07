module Glue.Lib.Collections.Remove where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared, wrapMap, wrapSet)

remove :: IR Eval
remove = NativeFunc removeImpl

removeImpl :: IR Eval -> Eval (IR Eval)
removeImpl collection = pure $ NativeFunc (removeWith collection)

removeWith :: IR Eval -> IR Eval -> Eval (IR Eval)
removeWith collection key =
    shared (pure . wrapMap . HM.delete key) (pure . wrapSet . HS.delete key) collection
