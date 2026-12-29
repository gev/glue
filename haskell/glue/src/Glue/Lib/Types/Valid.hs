module Glue.Lib.Types.Valid where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

valid :: Expr
valid = NativeFunc validImpl

validImpl :: Expr -> Eval Expr
validImpl t = do
    schema <- schemaOf t
    pure $ NativeFunc $ \x -> Bool <$> accepts schema x
