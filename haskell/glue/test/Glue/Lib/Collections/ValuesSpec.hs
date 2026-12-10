module Glue.Lib.Collections.ValuesSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Values qualified as Values
import Glue.Lib.Collections.Value (wrapMap)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Values" do
    it "returns the expected value" do
        result <- runEvalSimple (Values.valuesImpl (wrapMap $ HM.singleton (String "a") (Integer 1))) []
        case result of
            Left err -> expectationFailure $ "Values failed: " <> show err
            Right (value, _) -> value `shouldBe` List [Integer 1]
