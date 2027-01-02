module Glue.Lib.SQL where

import Glue.Eval (Eval)
import Glue.Lib.SQL.CreateTable qualified as CreateTable
import Glue.Lib.SQL.Params qualified as Params
import Glue.Lib.SQL.Query qualified as Query
import Glue.Lib.SQL.Render qualified as Render
import Glue.Lib.SQL.Run qualified as Run
import Glue.Lib.SQL.SchemaOf qualified as SchemaOf
import Glue.Lib.SQL.Table qualified as Table
import Glue.Module (ModuleInfo, nativeModule)

sql :: ModuleInfo Eval
sql =
    nativeModule
        "sql"
        [ ("table", Table.table)
        , ("create-table", CreateTable.createTable)
        , ("query", Query.query)
        , ("sql", Render.render)
        , ("params", Params.params)
        , ("schema-of", SchemaOf.schemaOf)
        , ("run", Run.run)
        ]
