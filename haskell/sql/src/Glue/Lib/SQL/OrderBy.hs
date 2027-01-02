module Glue.Lib.SQL.OrderBy (orderBy) where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Expression (Term (..), columnTerm)
import Glue.Lib.SQL.Fragment (identifier)
import Glue.Lib.SQL.Select (Projection)
import Glue.Lib.SQL.Variable (Scope, requireColumn)
import Glue.Lib.Types.Value (Expr)

orderBy :: Scope -> Projection -> Expr -> Eval Term
orderBy scope fields = \case
    List [Symbol "desc", key] -> withDirection " DESC" key
    List [Symbol "asc", key] -> withDirection " ASC" key
    key -> orderKey scope fields key
  where
    withDirection suffix key = do
        term <- orderKey scope fields key
        pure term{code = term.code <> suffix}

orderKey :: Scope -> Projection -> Expr -> Eval Term
orderKey scope fields = \case
    Symbol name | Just term <- lookup name fields ->
        pure term{code = identifier name}
    form -> do
        ref <- requireColumn scope form "Expected a column or output name in ORDER BY"
        pure (columnTerm ref)
