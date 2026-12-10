module Glue.Lib.Collections.EmptySetSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.EmptySet qualified as EmptySet
import Glue.Lib.Collections.Value (CollectionSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.EmptySet" do
    it "returns the expected value" do
        result <- runEvalSimple (EmptySet.emptySetImpl) []
        case result of
            Left err -> expectationFailure $ "EmptySet failed: " <> show err
            Right (value, _) -> (getValueFromIR value >>= extractValue :: Maybe CollectionSet) `shouldBe` Just HS.empty
