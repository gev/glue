module Glue.Lib.Types.ConstructSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.Types.Construct
import Glue.Lib.Types.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Construct" do
    it "returns the original value" do
        invoke (constructImpl one) (Integer 1) `returns` Integer 1
    it "rejects nonmembers" do
        fails (invoke (constructImpl one) (Integer 2))
