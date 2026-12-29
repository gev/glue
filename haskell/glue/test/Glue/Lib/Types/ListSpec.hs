module Glue.Lib.Types.ListSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.Types.Helpers (fails, one, returns)
import Glue.Lib.Types.List (listImpl)
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.List" do
    it "checks every element and rejects non-lists" do
        let xs = [List [], List [Integer 1, Integer 1], List [Integer 1, Integer 2], Integer 1, Void]
        checkLists one xs [True, True, False, False, False]
    it "accepts arbitrary elements for List Any" do
        checkLists (wrap (Predicate (const (pure True)))) [List [Void, Symbol "x", List []], String ""] [True, False]
    it "accepts only the empty list for List Never" do
        checkLists (wrap (Predicate (const (pure False)))) [List [], List [Void], Void] [True, False, False]
    it "checks nested lists recursively" do
        let run = do
                schema <- listImpl one >>= listImpl >>= schemaOf
                traverse (accepts schema) [List [List [Integer 1]], List [List [Integer 2]], List [Integer 1]]
        run `returns` [True, False, False]
    it "stops at the first mismatch" do
        let check Void = pure False
            check _ = failure "unexpected element"
        checkLists (wrap (Predicate check)) [List [Void, Integer 1]] [False]
    it "rejects an invalid element type" do
        fails (listImpl (Integer 1))

checkLists :: Expr -> [Expr] -> [Bool] -> Expectation
checkLists element xs expected = do
    let run = do
            schema <- listImpl element >>= schemaOf
            traverse (accepts schema) xs
    run `returns` expected
