module Glue.Lib.Collections.Contains where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (shared)

contains :: IR Eval
contains = NativeFunc containsImpl

containsImpl :: IR Eval -> Eval (IR Eval)
containsImpl key = pure $ NativeFunc (containsWith key)

containsWith :: IR Eval -> IR Eval -> Eval (IR Eval)
containsWith key collection =
    shared (pure . Bool . HM.member key) (pure . Bool . HS.member key) collection
