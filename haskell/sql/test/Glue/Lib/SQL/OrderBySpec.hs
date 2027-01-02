module Glue.Lib.SQL.OrderBySpec (spec) where

import Data.Text (Text)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.OrderBy" do
    it "sorts by output aliases and bound variables" do
        evaluate (query "(desc key) (asc ?id)")
            (String "SELECT \"t1\".\"id\" AS \"key\" FROM \"users\" AS \"t1\" ORDER BY \"key\" DESC, \"t1\".\"id\" ASC")

    it "rejects unknown output names" do
        rejects (query "missing") "Expected a column or output name"

query :: Text -> Text
query ordering = program
    [ "(type User (:id Integer))"
    , "(def users (table 'users User))"
    , "(sql (query (users :id ?id) (select (:key ?id)) (order-by " <> ordering <> ")))"
    ]
