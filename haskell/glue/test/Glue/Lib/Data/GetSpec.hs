module Glue.Lib.Data.GetSpec (spec) where

import Data.Map.Strict qualified as M
import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.Get qualified as Get
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.Get" do
        it "reads an object field using key-first argument order" do
            let object = Object $ M.singleton "id" (Integer 2)
            result <- runEvalSimple (apply Get.get [String "id", object]) []
            case result of
                Left err -> expectationFailure $ "get failed: " <> show err
                Right (value, _) -> value `shouldBe` Integer 2

