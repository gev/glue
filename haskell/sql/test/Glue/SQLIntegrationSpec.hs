module Glue.SQLIntegrationSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import Database.SQLite3 qualified as SQLite
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers (evaluateWith, program, rejectsWith, withDatabase)
import Glue.Lib.SQL.Run (database)
import Paths_sql (getDataFileName)
import Test.Hspec

spec :: Spec
spec = around withDatabase do
    it "groups lighting by room using either shared variables or explicit joins" \db -> do
        SQLite.exec db lightingData
        source <- getDataFileName "lighting.glue" >>= TextIO.readFile
        let row room watts = Object (Map.fromList [("room", String room), ("power", Float watts)])
            expected = List [row "Hall" 7.0, row "Office" 11.5]
            check = evaluateWith [("db", database db)]
        check source expected
        check explicitJoins expected

    it "distinguishes optional data, missing joins and zero counts" \db -> do
        SQLite.exec db "CREATE TABLE nodes (id INTEGER, parent INTEGER)"
        SQLite.exec db "INSERT INTO nodes VALUES (1, NULL), (2, 1)"
        let check body = evaluateWith [("db", database db)] (nodeQuery body)
            parent = Object . Map.singleton "parent"
        check "(nodes :parent ?p) (null? ?p) (select ?p)"
            (List [Object (Map.singleton "p" Void)])
        check "(from a nodes) (left-join b nodes (eq a.parent b.id)) \
            \(select (:parent b.id)) (order-by a.id)"
            (List [parent Void, parent (Integer 1)])
        check "(nodes :id ?id) (> ?id 10) (select (:n (count) :total (sum ?id)))"
            (List [Object (Map.fromList [("n", Integer 0), ("total", Void)])])

    it "executes a parameterized query as a source and checks stored enum values" \db -> do
        SQLite.exec db "CREATE TABLE jobs (id INTEGER, state TEXT)"
        SQLite.exec db "INSERT INTO jobs VALUES (1,'new'), (2,'paid'), (3,'broken')"
        let env = [("db", database db)]
            paid = jobs "(run db (query (from j (by-state 'paid)) (where (> j.id 1)) \
                \(select (:next (+ j.id 10))) (limit 1)))"
            allStates = jobs "(run db (query (jobs :state ?state) (select ?state)))"
        evaluateWith env paid (List [Object (Map.singleton "next" (Integer 12))])
        rejectsWith env allStates "does not satisfy"
        rejectsWith env (jobs "(by-state 'broken)") "Invalid value"

nodeQuery :: Text.Text -> Text.Text
nodeQuery body = program
    [ "(type Node (:id Integer :parent (union Integer Void)))"
    , "(def nodes (table 'nodes Node))"
    , "(run db (query " <> body <> "))"
    ]

jobs :: Text.Text -> Text.Text
jobs body = program
    [ "(type State 'new 'paid)"
    , "(type Job (:id Integer :state State))"
    , "(def jobs (table 'jobs Job))"
    , "(def (by-state s) (query (jobs :id ?id :state s) (select ?id)))"
    , body
    ]

lightingData :: Text.Text
lightingData = Text.unlines
    [ "CREATE TABLE rooms (id INTEGER, name TEXT);"
    , "CREATE TABLE devices (id INTEGER, room_id INTEGER);"
    , "CREATE TABLE channels (device_id INTEGER, kind TEXT, power REAL);"
    , "INSERT INTO rooms VALUES (1, 'Office'), (2, 'Hall'), (3, 'Garage');"
    , "INSERT INTO devices VALUES (11, 1), (12, 2), (13, 1), (14, 3);"
    , "INSERT INTO channels VALUES (11, 'lighting', 3.5), (12, 'lighting', 7.0),"
    , "    (13, 'lighting', 8.0), (12, 'heating', 300), (14, 'heating', 500);"
    ]

explicitJoins :: Text.Text
explicitJoins =
    Text.unlines
        [ "(do"
        , "  (type Room (:id Integer :name String))"
        , "  (type Device (:id Integer :room_id Integer))"
        , "  (type Channel (:device_id Integer :kind String :power Float))"
        , "  (def rooms (table 'rooms Room))"
        , "  (def devices (table 'devices Device))"
        , "  (def channels (table 'channels Channel))"
        , "  (def (usage category)"
        , "    (query"
        , "      (from r rooms)"
        , "      (join d devices (eq d.room_id r.id))"
        , "      (join c channels (eq c.device_id d.id))"
        , "      (where (eq c.kind category))"
        , "      (group-by r.id r.name)"
        , "      (select (:room r.name :power (sum c.power)))"
        , "      (order-by r.name)))"
        , "  (run db (usage \"lighting\")))"
        ]
