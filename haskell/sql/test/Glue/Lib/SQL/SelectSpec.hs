module Glue.Lib.SQL.SelectSpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Select" do
    it "retains explicit column order" do
        evaluate (query "u.name u.id")
            (String "SELECT \"u\".\"name\" AS \"name\", \"u\".\"id\" AS \"id\" FROM \"users\" AS \"u\"")

    it "expands the complete record deterministically" do
        evaluate (query "u")
            (String "SELECT \"u\".\"id\" AS \"id\", \"u\".\"name\" AS \"name\" FROM \"users\" AS \"u\"")

    it "requires distinct, known column names" do
        rejects (query "u.missing") "Unknown column u.missing"
        rejects (query "u.id u.id") "Duplicate output column"
        rejects (query "(+ u.id 1)") "Give computed columns a name"

    it "checks aliases for duplicates without regard to case" do
        rejects (query "(:name u.name :NAME u.id)") "Duplicate output column"

query :: Text -> Text
query projection = program
    [ "(type User (:id Integer :name String))"
    , "(def users (table 'users User))"
    , "(sql (query (from u users) (select " <> projection <> ")))"
    ]
