module Glue.Lib.Collections.SubsetSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Subset qualified as Subset
import Glue.Lib.Collections.Value (wrapSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Subset" do
        it "checks whether the candidate is a subset" do
            let candidate = wrapSet $ HS.singleton (Integer 1)
            let target = wrapSet $ HS.fromList [Integer 1, Integer 2]
            result <- runEvalSimple (Subset.subsetWith candidate target) []
            case result of
                Left err -> expectationFailure $ "subset? failed: " <> show err
                Right (value, _) -> value `shouldBe` Bool True

