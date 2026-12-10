module Glue.Lib.Data.EmptySpec (spec) where

import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.Empty qualified as Empty
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.Empty" do
    it "handles Void" do
        result <- runEvalSimple (apply Empty.empty [Void]) []
        case result of
            Left err -> expectationFailure $ "Empty failed: " <> show err
            Right (value, _) -> value `shouldBe` Bool True
