module Glue.Lib.Data.SizeSpec (spec) where

import Data.Map.Strict qualified as M
import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.Size qualified as Size
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.Size" do
        it "counts object fields" do
            let object = Object $ M.fromList [("a", Integer 1), ("b", Integer 2)]
            result <- runEvalSimple (apply Size.size [object]) []
            case result of
                Left err -> expectationFailure $ "size failed: " <> show err
                Right (value, _) -> value `shouldBe` Integer 2

        it "returns zero for Void" do
            result <- runEvalSimple (apply Size.size [Void]) []
            case result of
                Left err -> expectationFailure $ "size failed: " <> show err
                Right (value, _) -> value `shouldBe` Integer 0
