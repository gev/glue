module Glue.Lib.SQL.QuerySpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Query" do
    it "supports direct constraints, HAVING and LIMIT" do
        evaluate (query "(>= ?age 20) (group-by ?name) (having (> (count) 3)) \
            \(select (:name ?name :total (count))) (order-by (desc total)) (limit 10)")
            (List [Integer 20, Integer 3, Integer 10])

    it "requires a source and projection" do
        rejects "(query (select ?x))" "Missing query source"
        rejects (query "(where (> ?age 1))") "nonempty SELECT"
        rejects (query "(select ?name) (select ?age)") "duplicate select"

    it "checks grouping of every non-aggregate column" do
        rejects (query "(select (:name ?name :total (count)))") "outside GROUP BY"
        rejects (query "(group-by ?age) (select ?age) (order-by ?name)") "outside GROUP BY"
        rejects (query "(select ?name) (having (> ?age 0))") "HAVING requires"

    it "rejects invalid limits" do
        rejects (query "(select ?age) (limit -1)") "nonnegative integer"
        rejects (query "(select ?age) (limit 1 2)") "one LIMIT"
        rejects (query "(select ?age) (limit ?age)") "LIMIT cannot refer"

query :: Text -> Text
query body = program
    [ "(type User (:age Integer :name String))"
    , "(def users (table 'users User))"
    , "(params (query (users :age ?age :name ?name) " <> body <> "))"
    ]
