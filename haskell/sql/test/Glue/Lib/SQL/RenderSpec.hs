module Glue.Lib.SQL.RenderSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Render" do
    it "renders quoted aliases and a placeholder for a filter value" do
        evaluate
            "(do (type User (:name String :age Integer)) (def users (table 'users User)) \
            \(sql (query (from u users) (where (>= u.age 18)) (select u.name))))"
            (String "SELECT \"u\".\"name\" AS \"name\" FROM \"users\" AS \"u\" WHERE (\"u\".\"age\" >= ?)")

    it "quotes a table name containing a double quote" do
        evaluateWith [("name", String "user\" log")]
            "(do (type User (:id Integer)) (def users (table name User)) (sql (query (from u users) (select u.id))))"
            (String "SELECT \"u\".\"id\" AS \"id\" FROM \"user\"\" log\" AS \"u\"")

    it "rejects raw SQL" do
        rejects "(sql \"SELECT 1\")" "Expected a query"
