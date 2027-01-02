module Glue.Lib.Types.MatchSpec (spec) where

import Data.Map.Strict qualified as Map
import Glue.IR (IR (..))
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Match
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Match" do
    it "selects the first match without evaluating later branches" do
        let branch = List [one, Integer 42]
        matchImpl [Integer 1, branch, List [Symbol "_", Symbol "missing"]] `returns` Integer 42
    it "uses a wildcard as fallback" do
        choose [List [one, Void], List [Symbol "_", Integer 2]] (Integer 3) `returns` Integer 2
    it "checks repeated field bindings" do
        let props = Map.fromList [("x", Integer 1), ("y", Integer 2)]
        bindFields props [("x", Symbol "?v"), ("y", Symbol "?v")] [] `returns` Nothing
    it "rejects a missing match" do
        fails (choose [List [one, Void]] Void)
