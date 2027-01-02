module Glue.Lib.SQL.FragmentSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Fragment" do
    it "quotes an identifier as a single name and doubles embedded quotes" do
        identifier "a.\"b" `shouldBe` Fragment "\"a.\"\"b\"" []

    it "keeps positional parameters in SQL order across nested fragments" do
        let values = [String "?", Integer 2, Bool False]
        parens (separate ", " (map parameter values)) `shouldBe` Fragment "(?, ?, ?)" values

    it "omits separators around an empty clause" do
        separate " AND " [] `shouldBe` mempty
