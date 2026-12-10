module Glue.Lib.Collections.PutSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Put qualified as Put
import Glue.Lib.Collections.Value (CollectionMap, wrapMap)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Put" do
        it "returns an updated map and preserves the original" do
            let original = wrapMap $ HM.singleton (String "a") (Integer 1)
            result <- runEvalSimple (Put.putValue (String "a") (Integer 2) original) []
            case result of
                Left err -> expectationFailure $ "put failed: " <> show err
                Right (value, _) -> do
                    (getValueFromIR value >>= extractValue :: Maybe CollectionMap)
                        `shouldBe` Just (HM.singleton (String "a") (Integer 2))
                    (getValueFromIR original >>= extractValue :: Maybe CollectionMap)
                        `shouldBe` Just (HM.singleton (String "a") (Integer 1))

        it "rejects an object target" do
            result <- runEvalSimple (Put.putValue (String "a") (Integer 2) $ Object mempty) []
            case result of
                Left _ -> pure ()
                Right _ -> expectationFailure "put should reject an object"

