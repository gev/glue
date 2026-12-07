module Glue.Lib.Collections.EmptySet where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (wrapSet)

emptySet :: IR Eval
emptySet = Evaluable emptySetImpl

emptySetImpl :: Eval (IR Eval)
emptySetImpl = pure $ wrapSet HS.empty
