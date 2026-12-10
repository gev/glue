module Glue.Lib.Collections.MapFromListSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.MapFromList qualified as MapFromList
import Glue.Lib.Collections.Value (CollectionMap)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.MapFromList" do
        it "uses the last value for duplicate keys" do
            let entries = List [List [String "a", Integer 1], List [String "a", Integer 2]]
            result <- runEvalSimple (MapFromList.mapFromListImpl entries) []
            case result of
                Left err -> expectationFailure $ "map-from-list failed: " <> show err
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionMap)
                        `shouldBe` Just (HM.singleton (String "a") (Integer 2))

        it "rejects malformed entries" do
            result <- runEvalSimple (MapFromList.mapFromListImpl $ List [List [Integer 1]]) []
            case result of
                Left _ -> pure ()
                Right _ -> expectationFailure "map-from-list should reject an incomplete entry"

