module Glue.Lib.Collections.EmptyMapSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.EmptyMap qualified as EmptyMap
import Glue.Lib.Collections.Value (CollectionMap)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.EmptyMap" do
    it "returns the expected value" do
        result <- runEvalSimple (EmptyMap.emptyMapImpl) []
        case result of
            Left err -> expectationFailure $ "EmptyMap failed: " <> show err
            Right (value, _) -> (getValueFromIR value >>= extractValue :: Maybe CollectionMap) `shouldBe` Just HM.empty
