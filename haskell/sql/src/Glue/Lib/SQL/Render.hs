module Glue.Lib.SQL.Render where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment (Fragment (..))
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr)

render :: Expr
render = NativeFunc \value -> do
    sql <- statementOf value
    pure (String sql.sqlText)
