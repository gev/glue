module Glue.Lib.Types.UnionSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Union
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Union" do
    it "checks both operands in argument order" do
        let a = wrap (Choices [Integer 1, Integer 2])
            b = wrap (Choices [Integer 2, Integer 3])
            run = do
                schema <- invoke (unionImpl a) b >>= schemaOf
                traverse (accepts schema . Integer) [1 .. 4]
        run `returns` [True, True, True, False]
    it "skips an unnecessary predicate" do
        let bad = wrap (Predicate (const (failure "unexpected call")))
            run = do
                schema <- invoke (unionImpl one) bad >>= schemaOf
                accepts schema (Integer 1)
        run `returns` True
    it "rejects an invalid right operand" do
        fails (invoke (unionImpl one) Void)
