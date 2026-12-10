module Glue.Lib.Data.Contains where

import Data.HashSet qualified as HS
import Data.HashMap.Strict qualified as HM
import Data.Map.Strict qualified as M
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (invalid, shared)

contains :: IR Eval
contains = NativeFunc containsImpl

containsImpl :: IR Eval -> Eval (IR Eval)
containsImpl key = pure $ NativeFunc (containsWith key)

containsWith :: IR Eval -> IR Eval -> Eval (IR Eval)
containsWith _ Void = pure $ Bool False
containsWith key (List items) = pure $ Bool $ key `elem` items
containsWith (String key) (Object fields) = pure $ Bool $ M.member key fields
containsWith (Symbol key) (Object fields) = pure $ Bool $ M.member key fields
containsWith _ (Object _) = invalid ["field name"]
containsWith key collection =
    shared (pure . Bool . HM.member key) (pure . Bool . HS.member key) collection
