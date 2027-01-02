module Glue.Lib.SQL.ExpressionSpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Expression" do
    it "checks boolean operators and preserves quoted symbols" do
        evaluate (query "(where (and o.ok (not (eq o.state 'new)) (or (> o.amount 5) (< o.amount 2)))) (select o.state)")
            (List [Symbol "new", Integer 5, Integer 2])

    it "rejects mismatched comparisons and non-boolean filters" do
        rejects (query "(where (> o.amount \"100\")) (select o)") "Incompatible comparison types"
        rejects (query "(where o.amount) (select o)") "Expected a boolean condition"

    it "validates enumerations on either side of equality" do
        rejects (query "(where (eq o.state 'unknown)) (select o)") "Invalid value"
        rejects (query "(where (eq 'unknown o.state)) (select o)") "Invalid value"

    it "rejects invalid aggregates before preparing a statement" do
        rejects (query "(select (:total (sum o.state)))") "Expected a numeric"
        rejects (query "(select (:total (sum (count))))") "Nested aggregate"
        rejects (query "(where (> (count) 0)) (select o)") "Aggregate in JOIN or WHERE"

    it "does not interpret arbitrary function names as SQL" do
        rejects (query "(select (:total (mystery o.amount)))") "Unsupported SQL expression"

query :: Text -> Text
query body = program
    [ "(type State 'paid 'new)"
    , "(type Order (:amount Integer :state State :ok Bool))"
    , "(def orders (table 'orders Order))"
    , "(params (query (from o orders) " <> body <> "))"
    ]
