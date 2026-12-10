module Glue.Lib.Data.MergeSpec (spec) where

import Data.Map.Strict qualified as M
import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.Merge qualified as Merge
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.Merge" do
    it "merges objects and gives incoming fields precedence" do
        let incoming = Object $ M.fromList [("name", String "new")]
        let target = Object $ M.fromList [("name", String "old"), ("id", Integer 1)]
        result <- runEvalSimple (apply Merge.merge [incoming, target]) []
        case result of
            Left err -> expectationFailure $ "Merge failed: " <> show err
            Right (value, _) -> value `shouldBe` Object (M.fromList [("name", String "new"), ("id", Integer 1)])

    it "accepts Void on either side" do
        let object = Object $ M.singleton "id" (Integer 1)
        mapM_ (\args -> do
            result <- runEvalSimple (apply Merge.merge args) []
            case result of
                Left err -> expectationFailure $ "Merge failed: " <> show err
                Right (value, _) -> value `shouldBe` object) [[Void, object], [object, Void]]

    it "rejects objects merged with lists" do
        result <- runEvalSimple (apply Merge.merge [Object M.empty, List []]) []
        case result of
            Left _ -> pure ()
            Right _ -> expectationFailure "Merge should reject incompatible types"
