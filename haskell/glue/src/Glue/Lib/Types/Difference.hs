module Glue.Lib.Types.Difference where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

difference :: Expr
difference = NativeFunc differenceImpl

differenceImpl :: Expr -> Eval Expr
differenceImpl = binary Difference
