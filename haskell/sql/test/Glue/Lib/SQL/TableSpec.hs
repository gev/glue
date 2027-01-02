module Glue.Lib.SQL.TableSpec (spec) where

import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Table" do
    it "accepts a named record with aliases, refined numbers and symbolic choices" do
        let source = program
                [ "(type Id Integer)"
                , "(type State 'off 'on)"
                , "(type Power (intersection Number (lambda (x) (> x 0))))"
                , "(type Device (:id Id :state State :power Power))"
                , "(def devices (table 'devices Device))"
                , "true"
                ]
        evaluate source (Bool True)

    it "requires a valid table name" do
        rejects "(table 42 Integer)" "Expected a table name"
        rejects "(table \"\" Integer)" "nonempty identifier"
        rejectsWith [("name", String "t\0more")] "(table name Integer)" "without NUL"

    it "requires a record with representable SQL columns" do
        let users fields = program ["(type User " <> fields <> ")", "(table 'users User)"]
        rejects "(table 'users Integer)" "Expected a record type"
        rejects (users "(:tags (List String))") "Unsupported SQL type for column tags"
        rejects (users "(:name (union String Bool))") "Unsupported SQL type for column name"
