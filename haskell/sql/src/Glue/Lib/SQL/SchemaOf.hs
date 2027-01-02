module Glue.Lib.SQL.SchemaOf where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr, wrap)

schemaOf :: Expr
schemaOf = NativeFunc \value -> do
    q <- expectQuery value
    pure (wrap (rowSchema q.output))
