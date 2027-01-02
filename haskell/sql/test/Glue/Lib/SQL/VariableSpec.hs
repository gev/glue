module Glue.Lib.SQL.VariableSpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Variable" do
    it "joins repeated names within a single pattern and ignores wildcards" do
        evaluate (query "(sql (query (edges :src ?x :dst ?x :label _) (select ?x)))")
            (String "SELECT \"t1\".\"dst\" AS \"x\" FROM \"edges\" AS \"t1\" WHERE (\"t1\".\"dst\" = \"t1\".\"src\")")

    it "keeps variables local even if Glue has bound the same name" do
        evaluate (query "(def ?x 9) (def q (query (edges :src ?x) (select ?x))) (list ?x (params q))")
            (List [Integer 9, List []])

    it "rejects a variable not bound by the current query" do
        rejects (query "(def ?x 9) (query (edges :src ?other) (select ?x))") "Unbound SQL variable ?x"
        rejects (query "(query (edges :src ?) (select ?))") "Expected a name"

    it "checks both ends of a shared variable before execution" do
        rejects (query "(query (edges :src ?key) (edges :label ?key) (select ?key))")
            "Incompatible column types for ?key"

    it "checks column names even for wildcards" do
        rejects (query "(query (edges :src ?x :missing _) (select ?x))") "Unknown column t1.missing"

query :: Text -> Text
query body = program
    [ "(type Edge (:src Integer :dst Integer :label String))"
    , "(def edges (table 'edges Edge))"
    , body
    ]
