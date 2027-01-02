module Glue.Lib.SQL.ValueSpec (spec) where

import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Scalar (..), Schema (..), accepts)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Value" do
    it "allows numeric comparisons but distinguishes text, symbols and booleans" do
        compatible (Exact SInteger) (Exact SFloat) `shouldBe` True
        compatible Number (Exact SInteger) `shouldBe` True
        compatible (Exact SString) (Exact SSymbol) `shouldBe` False
        compatible (Exact SBool) (Exact SInteger) `shouldBe` False

    it "preserves refinements without evaluating predicates to determine storage" do
        let check = NativeFunc \_ -> failure "unexpected probe"
            schema = Intersection (Scalar SInteger) (Predicate check)
        runEvalSimple (fieldOf "id" schema) [mempty] >>= \case
            Left err -> expectationFailure (show err)
            Right (field, _) -> field.kind `shouldBe` Exact SInteger

    it "adds void to nullable fields without weakening their other constraints" do
        let field = nullableField (Field (Exact SSymbol) (Choices [Symbol "on"]) False)
        runEvalSimple (traverse (accepts field.schema) [Void, Symbol "on", Symbol "off"]) [mempty] >>= \case
            Left err -> expectationFailure (show err)
            Right (checks, _) -> checks `shouldBe` [True, True, False]
