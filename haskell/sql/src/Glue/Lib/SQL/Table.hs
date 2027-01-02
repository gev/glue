module Glue.Lib.SQL.Table where

import Control.Monad (when)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval)
import Glue.IR (IR (..), hostValue)
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr, Schema (Record), schemaOf)

table :: Expr
table = NativeFunc tableImpl

tableImpl :: Expr -> Eval Expr
tableImpl arg = do
    name <- case arg of
        Symbol s -> pure s
        String s -> pure s
        _ -> failure "Expected a table name"
    checkName name
    pure (NativeFunc (buildTable name))

buildTable :: Text -> Expr -> Eval Expr
buildTable name t = do
    fields <- schemaOf t >>= \case
        Record fields -> pure fields
        _ -> failure "Expected a record type for table"
    when (Map.null fields) do
        failure "Expected at least one column"
    mapM_ checkName (Map.keys fields)
    columns <- Map.traverseWithKey fieldOf fields
    let value = hostValue (Table name columns)
    pure (NativeValue value)
