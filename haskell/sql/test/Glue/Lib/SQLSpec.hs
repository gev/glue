module Glue.Lib.SQLSpec (spec) where

import Glue.Lib.SQL (sql)
import Glue.Module (ModuleInfo (..))
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL" do
    it "exports the SQL module" do
        sql.moduleName `shouldBe` "sql"
        sql.exports `shouldMatchList` ["table", "create-table", "query", "sql", "params", "schema-of", "run"]
