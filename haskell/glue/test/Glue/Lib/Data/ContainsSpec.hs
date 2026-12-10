module Glue.Lib.Data.ContainsSpec (spec) where

import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Data.Contains (contains)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Data.Contains (Test member function)" do
    it "returns true for item in list" do
        let args = [Integer 2, List [Integer 1, Integer 2, Integer 3]]
        result <- runEvalSimple (apply contains args) []
        case result of
            Left err -> expectationFailure $ "Member failed: " <> show err
            Right (res, _) -> res `shouldBe` Bool True

    it "returns false for item not in list" do
        let args = [Integer 4, List [Integer 1, Integer 2, Integer 3]]
        result <- runEvalSimple (apply contains args) []
        case result of
            Left err -> expectationFailure $ "Member failed: " <> show err
            Right (res, _) -> res `shouldBe` Bool False

    it "returns true for string in list" do
        let args = [String "hello", List [String "world", String "hello", String "test"]]
        result <- runEvalSimple (apply contains args) []
        case result of
            Left err -> expectationFailure $ "Member failed: " <> show err
            Right (res, _) -> res `shouldBe` Bool True

    it "returns false for empty list" do
        let args = [Integer 1, List []]
        result <- runEvalSimple (apply contains args) []
        case result of
            Left err -> expectationFailure $ "Member failed: " <> show err
            Right (res, _) -> res `shouldBe` Bool False

    it "fails on non-list second argument" do
        let args = [Integer 1, Integer 42]
        result <- runEvalSimple (apply contains args) []
        case result of
            Left _ -> pure () -- Expected error
            Right _ -> expectationFailure "Member should fail on non-list"
