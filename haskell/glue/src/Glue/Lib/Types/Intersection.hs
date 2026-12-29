module Glue.Lib.Types.Intersection where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

intersection :: Expr
intersection = NativeFunc intersectionImpl

intersectionImpl :: Expr -> Eval Expr
intersectionImpl = binary Intersection
