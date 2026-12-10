module Glue.Lib.List.InsertSpec (spec) where

import Glue.Eval (apply, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.List.Insert qualified as Insert
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.List.Insert" do
    it "inserts an element into a list" do
        result <- runEvalSimple (apply Insert.insert [Integer 1, Integer 9, List [Integer 1, Integer 2]]) []
        case result of
            Left err -> expectationFailure $ "Insert failed: " <> show err
            Right (value, _) -> value `shouldBe` List [Integer 1, Integer 9, Integer 2]

    it "inserts a substring at a Unicode code point" do
        result <- runEvalSimple (apply Insert.insert [Integer 1, String "XY", String "😀x"]) []
        case result of
            Left err -> expectationFailure $ "Insert failed: " <> show err
            Right (value, _) -> value `shouldBe` String "😀XYx"

    it "rejects an index past the end" do
        result <- runEvalSimple (apply Insert.insert [Integer 2, String "x", String "a"]) []
        case result of
            Left _ -> pure ()
            Right _ -> expectationFailure "Insert should reject an out-of-range index"
