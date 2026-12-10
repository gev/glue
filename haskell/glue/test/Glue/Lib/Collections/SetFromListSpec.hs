module Glue.Lib.Collections.SetFromListSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.SetFromList qualified as SetFromList
import Glue.Lib.Collections.Value (CollectionSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.SetFromList" do
        it "removes duplicate elements" do
            result <- runEvalSimple (SetFromList.setFromListImpl $ List [Integer 1, Integer 1, Integer 2]) []
            case result of
                Left err -> expectationFailure $ "set-from-list failed: " <> show err
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionSet)
                        `shouldBe` Just (HS.fromList [Integer 1, Integer 2])

        it "rejects a non-list argument" do
            result <- runEvalSimple (SetFromList.setFromListImpl Void) []
            case result of
                Left _ -> pure ()
                Right _ -> expectationFailure "set-from-list should reject Void"

