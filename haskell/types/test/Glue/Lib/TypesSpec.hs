module Glue.Lib.TypesSpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.Types (types)
import Glue.Lib.Types.Helpers (returns)
import Glue.Lib.Types.Value (Expr, Scalar (..), Schema (Scalar), accepts, schemaOf)
import Glue.Module (ModuleInfo (..))
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types" do
    it "exports the types module" do
        types.moduleName `shouldBe` "types"
        types.exports `shouldMatchList`
            [ "type", "valid?", "construct", "describe", "match", "union", "intersection", "difference", "complement"
            , "Any", "Never", "Void", "Integer", "Float", "Number", "String", "Bool", "Symbol", "List", "Object"
            ]
    it "preserves scalar kinds in the primitive schemas" do
        let kind name = case lookup name types.definitions of
                Just t -> schemaOf t >>= \case
                    Scalar k -> pure (Just k)
                    _ -> pure Nothing
                Nothing -> pure Nothing
        traverse kind ["Integer", "Float", "String", "Bool", "Symbol"]
            `returns` map Just [SInteger, SFloat, SString, SBool, SSymbol]
    it "accepts only boolean values in Bool" do
        checkType "Bool" [Bool True, Bool False, Integer 1, Integer 0, String "true", Symbol "false", Void]
            [True, True, False, False, False, False, False]
    it "accepts only void in Void" do
        checkType "Void" [Void, List [], Bool False, Integer 0, String ""] [True, False, False, False, False]
    it "accepts both numeric representations in Number" do
        checkType "Number" [Integer 1, Float 1.5, String "1", Void, Bool True] [True, True, False, False, False]

checkType :: Text -> [Expr] -> [Bool] -> Expectation
checkType name values expected = case lookup name types.definitions of
    Nothing -> expectationFailure ("Missing type " <> show name)
    Just t -> (schemaOf t >>= \schema -> traverse (accepts schema) values) `returns` expected
