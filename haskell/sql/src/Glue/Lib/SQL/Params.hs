module Glue.Lib.SQL.Params where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment (Fragment (..))
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr)

params :: Expr
params = NativeFunc \value -> do
    q <- expectQuery value
    pure (List q.statement.parameters)
