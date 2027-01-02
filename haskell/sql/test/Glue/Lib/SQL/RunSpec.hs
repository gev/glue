module Glue.Lib.SQL.RunSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Database.SQLite3 qualified as SQLite
import Glue.IR (IR (..), hostValue)
import Glue.Lib.SQL.Fragment (Fragment (..))
import Glue.Lib.SQL.Helpers
import Glue.Lib.SQL.Run (database)
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr, Scalar (..), Schema (..))
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Run" do
    around withDatabase do
        it "round trips bound scalars with the declared types and projection order" \db -> do
            let text = String "O'Reilly'); DROP TABLE users; --"
                args = [Bool True, Symbol "paid", text, Integer 17, Float 1.5]
                names = ["ok", "status", "name", "id", "amount"]
                fields = map scalar [SBool, SSymbol, SString, SInteger, SFloat]
                query = Query (Fragment "SELECT ?, ?, ?, ?, ?" args) (zip names fields)
                expected = Object (Map.fromList (zip names args))
            check db query (List [expected])

        it "preserves integer and floating representations of Number" \db -> do
            let number = Field Number (Union (Scalar SInteger) (Scalar SFloat)) False
                query = column "SELECT 2 UNION ALL SELECT 1.5" number
            check db query (List [row (Integer 2), row (Float 1.5)])

        it "returns an empty list for an empty result" \db -> do
            let query = column "SELECT 1 WHERE 0" (scalar SInteger)
            check db query (List [])

        it "decodes SQL NULL only for nullable fields" \db -> do
            let query = column "SELECT NULL"
                field = scalar SFloat
            check db (query (nullableField field)) (List [row Void])
            reject db (query field) "Unexpected SQLite value"

        it "rejects integers other than zero or one in a Bool column" \db -> do
            let query = column "SELECT 2" (scalar SBool)
            reject db query "Unexpected SQLite value"

        it "validates the full declared type even when storage types match" \db -> do
            let choices = Choices [Symbol "paid", Symbol "new"]
                status = Field (Exact SSymbol) choices False
            reject db (column "SELECT 'invalid'" status) "does not satisfy"

        it "reports SQLite errors as Glue errors and keeps the connection usable" \db -> do
            let integer = scalar SInteger
            reject db (column "SELECT id FROM missing" integer) "sql-error"
            check db (column "SELECT 42" integer) (List [row (Integer 42)])
  where
    column sql field = Query sql [("x", field)]
    row = Object . Map.singleton "x"
    check db query = evaluateWith (bindings db query) "(run db q)"
    reject db query = rejectsWith (bindings db query) "(run db q)"

bindings :: SQLite.Database -> Query -> [(Text, Expr)]
bindings db query = [("db", database db), ("q", NativeValue (hostValue query))]
