module Types.Glue.Lib.Types.Valid (valid) where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Types.Glue.Lib.Types.Schema

valid :: Expr -> Eval Expr
valid constructor = do
    schema <- schemaOf constructor
    pure $ NativeFunc $ \value ->
        pure $ Bool $ either (const False) (const True) (check (nameOf schema) schema value)
