module Types.Glue.Lib.Select (select) where

import Control.Monad (filterM, unless)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

-- Match a partial record against already materialized Glue values.
select :: Expr
select = Special \case
    [List [constructor, patternExpr@Object{}], source] ->
        selectRows constructor patternExpr source
    _ -> failure "Expected a partial record and a list"

selectRows :: Expr -> Expr -> Expr -> Eval Expr
selectRows constructor patternExpr source = do
    fields <- eval constructor >>= schemaOf >>= \case
        Record fields -> pure fields
        _ -> failure "Expected a record type"
    props <- readPattern fields patternExpr
    rows <- eval source >>= \case
        List rows -> pure rows
        _ -> failure "Expected a list of records"
    List <$> filterM (matches (Record fields) props) rows

readPattern :: Map Text Schema -> Expr -> Eval (Map Text Expr)
readPattern fields form = eval form >>= \case
    value@(Object props) -> do
        let partial = Record (Map.intersection fields props)
        valid <- accepts partial value
        unless valid do
            failure "Invalid record pattern"
        pure props
    _ -> failure "Expected a record pattern"

matches :: Schema -> Map Text Expr -> Expr -> Eval Bool
matches schema props row@(Object fields)
    | Map.isSubmapOf props fields = accepts schema row
matches _ _ _ = pure False
