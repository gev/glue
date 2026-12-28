module Types.Glue.Lib.Select (select) where

import Data.Map.Strict qualified as Map
import Glue.Eval (eval)
import Glue.IR (IR (..))
import Types.Glue.Lib.Types.Construct (evaluateAs)
import Types.Glue.Lib.Types.Schema

-- Match a partial record against already materialized Glue values.
select :: Expr
select = Special $ \case
    [List [constructor, raw@Object{}], source] -> do
        schema <- eval constructor >>= schemaOf
        fields <- case schema of
            Record _ props -> pure props
            _ -> failure "Expected a record type"
        patternValue <- evaluateAs schema raw
        case patternValue of
            Object props -> do
                let partial = Record (nameOf schema) (Map.intersection fields props)
                either failure pure (check (nameOf schema) partial patternValue)
                eval source >>= \case
                    List rows -> pure (List (filter (matches schema props) rows))
                    _ -> failure "Expected a list of records"
            _ -> failure "Expected a record pattern"
    _ -> failure "Expected a partial record and a list"
  where
    matches schema props row@(Object fields) =
        Map.isSubmapOf props fields && check (nameOf schema) schema row == Right ()
    matches _ _ _ = False
