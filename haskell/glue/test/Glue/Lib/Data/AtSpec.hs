module Glue.Lib.Data.AtSpec (spec) where

import Data.Map.Strict qualified as M
import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.At qualified as At
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.At" do
        it "reads a Unicode character by index" do
            result <- runEvalSimple (apply At.at [String "😀x", Integer 1]) []
            case result of
                Left err -> expectationFailure $ "at failed: " <> show err
                Right (value, _) -> value `shouldBe` String "x"

        it "returns Void for an absent object field" do
            result <- runEvalSimple (apply At.at [Object M.empty, String "missing"]) []
            case result of
                Left err -> expectationFailure $ "at failed: " <> show err
                Right (value, _) -> value `shouldBe` Void

