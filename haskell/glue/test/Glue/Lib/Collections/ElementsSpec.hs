module Glue.Lib.Collections.ElementsSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Elements qualified as Elements
import Glue.Lib.Collections.Value (wrapSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Elements" do
    it "returns the expected value" do
        result <- runEvalSimple (Elements.elementsImpl (wrapSet $ HS.singleton (Integer 1))) []
        case result of
            Left err -> expectationFailure $ "Elements failed: " <> show err
            Right (value, _) -> value `shouldBe` List [Integer 1]
