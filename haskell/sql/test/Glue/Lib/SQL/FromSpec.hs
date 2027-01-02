module Glue.Lib.SQL.FromSpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.From" do
    it "accepts unqualified column names for a single implicit source" do
        evaluate (source "(sql (query (from users) (select id)))")
            (String "SELECT \"users\".\"id\" AS \"id\" FROM \"users\" AS \"users\"")

    it "keeps parameters in SQL order through a derived table" do
        evaluate (source "(def q (query (from u users) (where (> u.id 7)) (select u))) \
            \(params (query (from a q) (where (eq a.name \"Bob\")) (select (:key (+ a.id 1)))))")
            (List [Integer 1, Integer 7, String "Bob"])

    it "requires unique aliases and one initial source" do
        rejects (source "(query (from u users) (join U users true) (select u.id))") "duplicate source alias"
        rejects (source "(query (from u users) (from v users) (select u.id))") "Duplicate FROM"
        rejects (source "(query (join u users true) (select u.id))") "JOIN requires"

    it "checks JOIN against both schemas" do
        rejects (source "(query (from a users) (join b users (eq b.name a.id)) (select a.id))")
            "Incompatible comparison"
        rejects (source "(query (from a users) (join b users (eq c.id a.id)) (select a.id))")
            "Unknown source c"

    it "makes the right side of a left join nullable" do
        evaluate (source "(def q (query (from a users) (left-join b users (eq a.id b.id)) \
            \(select (:id a.id :other b.name)))) (valid? (schema-of q) (:id 1 :other void))")
            (Bool True)

source :: Text -> Text
source body = program
    [ "(type User (:id Integer :name String))"
    , "(def users (table 'users User))"
    , body
    ]
