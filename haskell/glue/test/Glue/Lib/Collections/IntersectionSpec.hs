module Glue.Lib.Collections.IntersectionSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Intersection qualified as Intersection
import Glue.Lib.Collections.Value (CollectionSet, wrapSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Intersection" do
        it "intersects a set with Void" do
            let values = wrapSet $ HS.singleton (Integer 1)
            result <- runEvalSimple (Intersection.intersectionWith Void values) []
            case result of
                Left err -> expectationFailure $ "intersection failed: " <> show err
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionSet)
                        `shouldBe` Just HS.empty

