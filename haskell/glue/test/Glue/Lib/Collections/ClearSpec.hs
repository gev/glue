module Glue.Lib.Collections.ClearSpec (spec) where

import Data.HashSet qualified as HS
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..), extractValue, getValueFromIR)
import Glue.Lib.Collections.Clear qualified as Clear
import Glue.Lib.Collections.Value (CollectionSet, wrapSet)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Clear" do
    it "returns the expected value" do
        result <- runEvalSimple (Clear.clearImpl (wrapSet $ HS.singleton (Integer 1))) []
        case result of
            Left err -> expectationFailure $ "Clear failed: " <> show err
            Right (value, _) -> (getValueFromIR value >>= extractValue :: Maybe CollectionSet) `shouldBe` Just HS.empty
