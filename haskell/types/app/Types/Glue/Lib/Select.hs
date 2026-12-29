module Types.Glue.Lib.Select (select) where

import Control.Monad (filterM, unless)
import Data.Map.Strict qualified as Map
import Glue.Eval (eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

-- Match a partial record against already materialized Glue values.
select :: Expr
select = Special $ \case
    [List [constructor, raw@Object{}], source] -> do
        schema <- eval constructor >>= schemaOf
        fields <- case schema of
            Record props -> pure props
            _ -> failure "Expected a record type"
        patternValue <- eval raw
        case patternValue of
            Object props -> do
                let partial = Record (Map.intersection fields props)
                ok <- accepts partial patternValue
                unless ok (failure "Invalid record pattern")
                eval source >>= \case
                    List rows -> List <$> filterM (matches schema props) rows
                    _ -> failure "Expected a list of records"
            _ -> failure "Expected a record pattern"
    _ -> failure "Expected a partial record and a list"
  where
    matches schema props row@(Object fields)
        | Map.isSubmapOf props fields = accepts schema row
    matches _ _ _ = pure False
