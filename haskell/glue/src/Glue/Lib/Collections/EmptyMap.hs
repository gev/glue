module Glue.Lib.Collections.EmptyMap where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (wrapMap)

emptyMap :: IR Eval
emptyMap = Evaluable emptyMapImpl

emptyMapImpl :: Eval (IR Eval)
emptyMapImpl = pure $ wrapMap HM.empty
