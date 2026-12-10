module Glue.Lib.Collections.UnionSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Union qualified as Union
import Glue.Lib.Collections.Value (CollectionSet, wrapSet)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (ioProperty)

spec :: Spec
spec = describe "Glue.Lib.Collections.Union" do
        it "unions two sets" do
            let left = wrapSet $ HS.fromList [Integer 1, Integer 2]
            let right = wrapSet $ HS.fromList [Integer 2, Integer 3]
            result <- runEvalSimple (Union.unionWith left right) []
            case result of
                Left err -> expectationFailure $ "union failed: " <> show err
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionSet)
                        `shouldBe` Just (HS.fromList [Integer 1, Integer 2, Integer 3])

        prop "union matches the set union of integer inputs" $ \(xs :: [Int]) (ys :: [Int]) -> ioProperty do
            let left = HS.fromList $ Integer <$> xs
            let right = HS.fromList $ Integer <$> ys
            result <- runEvalSimple (Union.unionWith (wrapSet left) (wrapSet right)) []
            pure $ case result of
                Left _ -> False
                Right (value, _) ->
                    (getValueFromIR value >>= extractValue :: Maybe CollectionSet)
                        == Just (HS.union left right)
