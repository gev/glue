module Glue.Lib.SQL.ParamsSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Params" do
    it "uses statement order even when the projection is written last" do
        evaluate
            "(do (type User (:age Integer)) (def users (table 'users User)) \
            \(params (query (from u users) (where (>= u.age 18)) (select (:next (+ u.age 1))))))"
            (List [Integer 1, Integer 18])

    it "keeps Glue values intact, including quotes and question marks" do
        let input = String "O'Brian ?' OR 1 = 1 --"
        evaluateWith [("input", input)]
            "(do (type User (:name String)) (def users (table 'users User)) \
            \(params (query (from u users) (where (eq u.name input)) (select u.name))))"
            (List [input])

    it "rejects values that are not queries" do
        rejects "(params 42)" "Expected a query"
