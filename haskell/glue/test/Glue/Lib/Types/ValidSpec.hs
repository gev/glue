module Glue.Lib.Types.ValidSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Valid
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Valid" do
    it "returns a reusable predicate" do
        let run = do
                f <- validImpl one
                traverse (invoke (pure f)) [Integer 1, Integer 2]
        run `returns` [Bool True, Bool False]
    it "rejects invalid types" do
        fails (validImpl (Integer 1))
    it "propagates predicate errors" do
        fails (invoke (validImpl (wrap (Predicate (const (failure "bad"))))) Void)
