module Glue.Lib.Types.DescribeSpec (spec) where

import Data.Map.Strict qualified as Map
import Glue.IR (IR (..))
import Glue.Lib.Types.Describe (describeImpl)
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Describe" do
    it "describes computed schemas without running predicates" do
        let schema = ListOf (Intersection (Scalar SInteger) (Predicate (const (failure "unexpected call"))))
        describeImpl (wrap schema) `returns`
            List [Symbol "List", List [Symbol "intersection", Symbol "Integer", Symbol "predicate"]]
    it "describes anonymous records structurally" do
        let field = Map.singleton "status"
            options = [Symbol "on", Symbol "off"]
        describeImpl (wrap (Record (field (Choices options)))) `returns` Object (field (List options))
    it "requires a type" do
        fails (describeImpl (Integer 1))
