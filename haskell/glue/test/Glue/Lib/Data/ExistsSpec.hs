module Glue.Lib.Data.ExistsSpec (spec) where

import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.Exists qualified as Exists
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.Exists" do
    it "handles Void" do
        result <- runEvalSimple (apply Exists.exists [Void]) []
        case result of
            Left err -> expectationFailure $ "Exists failed: " <> show err
            Right (value, _) -> value `shouldBe` Bool False
