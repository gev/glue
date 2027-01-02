module Glue.Lib.SQL.FunctionSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Function" do
    it "expands nested calls and keeps captured and outer values separate" do
        let source = withPeople
                [ "(def minimum 18)"
                , "(def (adult? age) (>= age minimum))"
                , "(def (eligible? person) (adult? person.age))"
                , "(def minimum 21)"
                , "(params (query (from p people) (eligible? p) (< p.age minimum) (select p)))"
                ]
        evaluate source (List [Integer 18, Integer 21])

    it "keeps each use of a parameter in binding order" do
        let source = withPeople
                [ "(def (twice x) (+ x x))"
                , "(params (query (from p people) (> (twice (+ p.age 1)) 20) (select p)))"
                ]
        evaluate source (List [Integer 1, Integer 1, Integer 20])

    it "rejects a partial call in a scalar expression" do
        rejects (predicateQuery "(def (above? low age) (> age low))" "(above? p.age)")
            "Wrong number of arguments"

    it "requires a single expression and a boolean result for a predicate" do
        rejects (predicateQuery "(def (test x) x (> x 0))" "(test p.age)") "single expression"
        rejects (predicateQuery "(def (test x) (+ x 1))" "(valid? test p.age)") "boolean condition"

    it "rejects unsupported native predicates without running them" do
        rejects (predicateQuery "(type Negative not)" "(valid? Negative p.age)") "opaque native predicate"

withPeople :: [Text] -> Text
withPeople forms = program
    [ "(type Person (:age Integer))"
    , "(def people (table 'people Person))"
    , Text.unlines forms
    ]

predicateQuery :: Text -> Text -> Text
predicateQuery declaration test = withPeople
    [ declaration
    , "(query (from p people) " <> test <> " (select p))"
    ]
