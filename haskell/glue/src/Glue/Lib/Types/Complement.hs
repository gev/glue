module Glue.Lib.Types.Complement where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

complement :: Expr
complement = NativeFunc complementImpl

complementImpl :: Expr -> Eval Expr
complementImpl t = wrap . Difference (Predicate (const (pure True))) <$> schemaOf t
