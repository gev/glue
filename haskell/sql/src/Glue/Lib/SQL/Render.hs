module Glue.Lib.SQL.Render where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment (Fragment (..))
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr)

render :: Expr
render = NativeFunc \value -> do
    q <- expectQuery value
    pure (String q.statement.sqlText)
