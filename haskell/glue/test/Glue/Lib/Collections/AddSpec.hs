module Glue.Lib.Collections.AddSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Add qualified as Add
import Glue.Lib.Collections.Value (CollectionSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Add" do
        it "adds an element to Void" do
            result <- runEvalSimple (Add.addWith (Integer 1) Void) []
            case result of
                Left err -> expectationFailure $ "add failed: " <> show err
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionSet)
                        `shouldBe` Just (HS.singleton $ Integer 1)

