module Glue.Lib.SQL.TermSpec (spec) where

import Data.Set qualified as Set
import Glue.Lib.SQL.Term
import Glue.Lib.SQL.Value
import Glue.Lib.SQL.Variable (Column (..))
import Glue.Lib.Types.Value (Scalar (..))
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Term" do
    it "keeps nullability and ungrouped columns when combining with an aggregate" do
        let integer = scalar SInteger
            amount = columnTerm (Column "o.amount" (nullableField integer))
            count = Term "COUNT(*)" integer Set.empty True
            result = combine "o.amount + COUNT(*)" integer [amount, count]
        result.field.nullable `shouldBe` True
        result.aggregated `shouldBe` True
        result.columns `shouldBe` Set.singleton "o.amount"
