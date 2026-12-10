module Glue.Lib.Data.Remove where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared, wrapMap, wrapSet)

remove :: IR Eval
remove = NativeFunc removeImpl

removeImpl :: IR Eval -> Eval (IR Eval)
removeImpl key = pure $ NativeFunc (removeWith key)

removeWith :: IR Eval -> IR Eval -> Eval (IR Eval)
removeWith _ Void = pure Void
removeWith key (List items) = pure $ List $ filter (/= key) items
removeWith key collection =
    shared (pure . wrapMap . HM.delete key) (pure . wrapSet . HS.delete key) collection
