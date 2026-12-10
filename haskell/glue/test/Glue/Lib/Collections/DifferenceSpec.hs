module Glue.Lib.Collections.DifferenceSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Difference qualified as Difference
import Glue.Lib.Collections.Value (CollectionSet, wrapSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Difference" do
        it "subtracts exclusions from the target" do
            let exclusions = wrapSet $ HS.singleton (Integer 1)
            let target = wrapSet $ HS.fromList [Integer 1, Integer 2]
            result <- runEvalSimple (Difference.differenceWith exclusions target) []
            case result of
                Left err -> expectationFailure $ "difference failed: " <> show err
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionSet)
                        `shouldBe` Just (HS.singleton $ Integer 2)

