module Glue.Lib.Types.Construct where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

construct :: Expr
construct = NativeFunc constructImpl

constructImpl :: Expr -> Eval Expr
constructImpl t = do
    schema <- schemaOf t
    pure $ NativeFunc $ \x -> do
        ok <- accepts schema x
        if ok then pure x else failure "Value does not belong to type"
