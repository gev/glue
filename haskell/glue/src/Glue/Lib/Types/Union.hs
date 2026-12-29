module Glue.Lib.Types.Union where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

union :: Expr
union = NativeFunc unionImpl

unionImpl :: Expr -> Eval Expr
unionImpl = binary Union
