module Glue.Lib.Types.List where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value (Expr, Schema (ListOf), schemaOf, wrap)

list :: Expr
list = NativeFunc listImpl

listImpl :: Expr -> Eval Expr
listImpl element = wrap . ListOf <$> schemaOf element
