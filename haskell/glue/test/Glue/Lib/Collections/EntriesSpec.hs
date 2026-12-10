module Glue.Lib.Collections.EntriesSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Entries qualified as Entries
import Glue.Lib.Collections.Value (wrapMap)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Collections.Entries" do
    it "returns the expected value" do
        result <- runEvalSimple (Entries.entriesImpl (wrapMap $ HM.singleton (String "a") (Integer 1))) []
        case result of
            Left err -> expectationFailure $ "Entries failed: " <> show err
            Right (value, _) -> value `shouldBe` List [List [String "a", Integer 1]]
