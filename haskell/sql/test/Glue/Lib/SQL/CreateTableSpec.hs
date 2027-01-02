module Glue.Lib.SQL.CreateTableSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite3 qualified as SQLite
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Glue.Lib.SQL.Run (database)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.CreateTable" do
    it "requires a table declaration" do
        rejects "(create-table 'users)" "Expected a table"
        rejects "(do (type User (:id Integer)) (create-table User))" "Expected a table"

    it "rejects an opaque native predicate instead of dropping the CHECK" do
        let source = program
                [ "(type Adult (intersection Integer (<= 18)))"
                , "(type Person (:age Adult))"
                , "(create-table (table 'people Person))"
                ]
        rejects source "opaque native predicate"

    it "rejects aggregates before sending a CHECK to SQLite" do
        let source = program
                [ "(def (unique? x) (eq (count x) 1))"
                , "(type Row (:id (intersection Integer unique?)))"
                , "(create-table (table 'rows Row))"
                ]
        rejects source "Aggregate in CHECK"

    around withDatabase do
        it "lets a refinement compare against a forbidden literal" \db -> do
            let source = program
                    [ "(def (nonzero? x) (ne x 0))"
                    , "(type Row (:n (intersection Integer nonzero?)))"
                    , "(run db (create-table (table 'numbers Row)))"
                    ]
            evaluateWith [("db", database db)] source Void
            SQLite.exec db "INSERT INTO numbers VALUES (-1), (1)"
            violates db "INSERT INTO numbers VALUES (0)"

        it "renders the exact stored DDL with quoted identifiers and no bound parameters" \db -> do
            let source action = program
                    [ "(type Name \"O'Reilly?\" \"Smith\")"
                    , "(type User (:name Name))"
                    , "(def ddl (create-table (table table-name User)))"
                    , action
                    ]
                check = evaluateWith [("db", database db), ("table-name", String "user?\" log")]
            check (source "(params ddl)") (List [])
            check (source "(run db ddl)") Void
            SQLite.withStatement db "SELECT sql FROM sqlite_master WHERE type = 'table'" \stmt -> do
                SQLite.step stmt `shouldReturn` SQLite.Row
                SQLite.columns stmt >>= \case
                    [SQLite.SQLText ddl] -> do
                        ddl `shouldSatisfy` Text.isPrefixOf "CREATE TABLE \"user?\"\" log\" (\"name\" TEXT NOT NULL CHECK "
                        check (source "(sql ddl)") (String ddl)
                    other -> expectationFailure (show other)
            SQLite.exec db "INSERT INTO \"user?\"\" log\" VALUES ('O''Reilly?')"
            violates db "INSERT INTO \"user?\"\" log\" VALUES ('Jones')"

        it "enforces captured range bounds and the integer storage class in SQLite" \db -> do
            let source = program
                    [ "(def (between? low high x) (and (>= x low) (<= x high)))"
                    , "(type (Range low high) (intersection Integer (between? low high)))"
                    , "(type Channel (:idx (Range 1 12)))"
                    , "(run db (create-table (table 'channels Channel)))"
                    ]
            evaluateWith [("db", database db)] source Void
            SQLite.exec db "INSERT INTO channels VALUES (1), (12)"
            violates db "INSERT INTO channels VALUES (0)"
            violates db "INSERT INTO channels VALUES (13)"
            violates db "INSERT INTO channels VALUES (2.5)"
            violates db "INSERT INTO channels VALUES (NULL)"

        it "supports nullable fields and rejects invalid flags or symbols" \db -> do
            let source = program
                    [ "(type Role 'lamp 'fan)"
                    , "(type Device (:active Bool :role Role :watts (union Float Void)))"
                    , "(run db (create-table (table 'devices Device)))"
                    ]
            evaluateWith [("db", database db)] source Void
            SQLite.exec db "INSERT INTO devices VALUES (1, 'lamp', 4.5), (0, 'fan', NULL)"
            violates db "INSERT INTO devices VALUES (2, 'lamp', NULL)"
            violates db "INSERT INTO devices VALUES (0, 'motor', 3.0)"
            violates db "INSERT INTO devices VALUES (0, 'fan', 'unknown')"

        it "preserves integer and real values of Number without coercing strings" \db -> do
            let source = program
                    [ "(type Sample (:value Number))"
                    , "(run db (create-table (table 'samples Sample)))"
                    ]
            evaluateWith [("db", database db)] source Void
            SQLite.exec db "INSERT INTO samples VALUES (1), (1.0)"
            SQLite.withStatement db "SELECT typeof(value) FROM samples ORDER BY rowid" \stmt -> do
                let expect kind = do
                        SQLite.step stmt `shouldReturn` SQLite.Row
                        SQLite.columns stmt `shouldReturn` [SQLite.SQLText kind]
                expect "integer"
                expect "real"
            violates db "INSERT INTO samples VALUES ('1')"
            violates db "INSERT INTO samples VALUES (x'00')"

violates :: SQLite.Database -> Text -> Expectation
violates db statement = SQLite.exec db statement `shouldThrow` constraint
  where
    constraint err = SQLite.sqlError err `elem`
        [SQLite.ErrorConstraint, SQLite.ErrorConstraintCheck, SQLite.ErrorConstraintNotNull]
