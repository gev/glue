module Glue.Lib.SQL.SchemaOfSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.SchemaOf" do
    it "returns the projected row type with renamed fields and preserved choices" do
        let source = program
                [ "(type State 'off 'on)"
                , "(type Device (:id Integer :state State))"
                , "(def devices (table 'devices Device))"
                , "(def q (query (from d devices) (select (:mode d.state))))"
                , "(def row (schema-of q))"
                , "(list (valid? row (:mode 'on))"
                , "      (valid? row (:mode 'unknown))"
                , "      (valid? row (:state 'on))"
                , "      (valid? row (:mode 'on :id 3)))"
                ]
        evaluate source (List [Bool True, Bool False, Bool False, Bool False])

    it "preserves user predicates in projected columns" do
        let source = program
                [ "(def (positive? x) (> x 0))"
                , "(type Id (intersection Integer positive?))"
                , "(type User (:id Id))"
                , "(def users (table 'users User))"
                , "(def row (schema-of (query (from u users) (select u.id))))"
                , "(list (valid? row (:id 3)) (valid? row (:id 0)))"
                ]
        evaluate source (List [Bool True, Bool False])

    it "rejects non-query values" do
        rejects "(schema-of Integer)" "Expected a query"
