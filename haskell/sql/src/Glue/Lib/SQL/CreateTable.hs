module Glue.Lib.SQL.CreateTable (createTable, createTableImpl) where

import Control.Monad (when)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval)
import Glue.IR (IR (..), extractValue, hostValue)
import Glue.Lib.SQL.Expression (Term (..), columnTerm, validTerm)
import Glue.Lib.SQL.Fragment
import Glue.Lib.SQL.Value
import Glue.Lib.SQL.Variable (Column (..))
import Glue.Lib.Types.Value (Expr, Scalar (..))

createTable :: Expr
createTable = NativeFunc createTableImpl

createTableImpl :: Expr -> Eval Expr
createTableImpl (NativeValue value) | Just (Table name fields) <- extractValue value = do
    definitions <- traverse columnDefinition (Map.toAscList fields)
    let body = parens (separate ", " definitions)
    statement <- inline ("CREATE TABLE " <> identifier name <> " " <> body)
    pure (NativeValue (hostValue (CreateTable statement)))
createTableImpl _ = failure "Expected a table for CREATE TABLE"

columnDefinition :: (Text, Field) -> Eval Fragment
columnDefinition (name, field) = do
    let ref = identifier name
        term = columnTerm (Column ref field)
        required = if field.nullable then mempty else " NOT NULL"
    check <- validTerm field.schema term
    when check.aggregated do
        failure "Aggregate in CHECK constraint"
    pure (ref <> " " <> affinity field.kind <> required <> " CHECK " <> parens check.code)

affinity :: Kind -> Fragment
affinity = \case
    Exact SInteger -> "INTEGER"
    Exact SFloat -> "REAL"
    Exact SBool -> "INTEGER"
    Exact SString -> "TEXT"
    Exact SSymbol -> "TEXT"
    -- BLOB affinity leaves both 1 and 1.0 unchanged. The CHECK restricts
    -- storage to integer and real, excluding actual blobs.
    Number -> "BLOB"
