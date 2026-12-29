module Glue.Lib.Types.ComplementSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.Types.Complement
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Complement" do
    it "inverts membership" do
        let run = do
                schema <- complementImpl one >>= schemaOf
                traverse (accepts schema) [Integer 1, Integer 2]
        run `returns` [False, True]
    it "rejects invalid operands" do
        fails (complementImpl Void)
