module Glue.Lib.Collections.KeysSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Keys qualified as Keys
import Glue.Lib.Collections.Value (wrapMap)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Keys" do
    it "returns the expected value" do
        result <- runEvalSimple (Keys.keysImpl (wrapMap $ HM.singleton (String "a") (Integer 1))) []
        case result of
            Left err -> expectationFailure $ "Keys failed: " <> show err
            Right (value, _) -> value `shouldBe` List [String "a"]
