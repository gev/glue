module Glue.Lib.SQL.ValidSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.IO qualified as TextIO
import Database.SQLite3 qualified as SQLite
import Glue.IR (IR (..))
import Glue.Lib.SQL.Helpers (evaluateWith, program, withDatabase)
import Glue.Lib.SQL.Run (database)
import Glue.Lib.Types.Value (Expr)
import Paths_sql (getDataFileName)
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Valid" do
    around withDatabase do
        it "runs the bundled example and partitions all channels" \db -> do
            loadChannels db
            source <- getDataFileName "channels.glue" >>= TextIO.readFile
            let expected = Map.fromList
                    [ ("valid", List [channel 1 1, channel 1 2, channel 2 1])
                    , ("violations", List [channel 1 0, channel 1 3, channel 2 2])
                    ]
            evaluateWith [("db", database db)] source (Object expected)

        it "uses each device's channel count in nested type families with either join syntax" \db -> do
            loadChannels db
            let expected = List [channel 1 1, channel 1 2, channel 2 1]
            check db channels
                [ "(devices :id ?device :channels ?count)"
                , "(channels :device_id ?device :index ?index)"
                , "(valid? (ChannelIndex ?count) ?index)"
                , "(select ?device ?index)"
                , "(order-by ?device ?index)"
                ] expected
            check db channels
                [ "(from d devices)"
                , "(join c channels (eq d.id c.device_id))"
                , "(where (valid? (ChannelIndex d.channels) c.index))"
                , "(select (:device d.id :index c.index))"
                , "(order-by d.id c.index)"
                ] expected

        it "finds indices below one and above the device-specific upper bound" \db -> do
            loadChannels db
            check db channels
                [ "(devices :id ?device :channels ?count)"
                , "(channels :device_id ?device :index ?index)"
                , "(not (valid? (ChannelIndex ?count) ?index))"
                , "(select ?device ?index)"
                , "(order-by ?device ?index)"
                ] (List [channel 1 0, channel 1 3, channel 2 2])

        it "allows a SQL expression as the upper bound" \db -> do
            loadChannels db
            check db channels
                [ "(devices :id ?device :channels ?count)"
                , "(channels :device_id ?device :index ?index)"
                , "(valid? (ChannelIndex (+ ?count 1)) ?index)"
                , "(select ?device ?index)"
                , "(order-by ?device ?index)"
                ] (List [channel 1 1, channel 1 2, channel 1 3, channel 2 1, channel 2 2])

        it "checks a record with a dependent field inside a Glue predicate" \db -> do
            loadChannels db
            let declarations = channels <>
                    [ "(type (Bounded n) (:device_id Integer :index (ChannelIndex n)))"
                    , "(def (fits? n row) (valid? (Bounded n) row))"
                    ]
            check db declarations
                [ "(from d devices)"
                , "(join c channels (eq d.id c.device_id))"
                , "(fits? d.channels c)"
                , "(select (:device d.id :index c.index))"
                , "(order-by d.id c.index)"
                ] (List [channel 1 1, channel 1 2, channel 2 1])

        it "projects validity as a Glue boolean for every row" \db -> do
            loadChannels db
            check db channels
                [ "(from d devices)"
                , "(join c channels (eq d.id c.device_id))"
                , "(select (:ok (valid? (ChannelIndex d.channels) c.index)))"
                , "(order-by d.id c.index)"
                ] (flags [False, True, True, False, True, False])

        it "expands a predicate using the bindings captured at its definition" \db -> do
            SQLite.exec db "CREATE TABLE people (age INTEGER)"
            SQLite.exec db "INSERT INTO people VALUES (17), (18), (20), (21)"
            let people =
                    [ "(type Person (:age Integer))"
                    , "(def people (table 'people Person))"
                    , "(def minimum 18)"
                    , "(def (adult? age) (>= age minimum))"
                    , "(def minimum 21)"
                    ]
            check db people
                [ "(people :age ?age)"
                , "(adult? ?age)"
                , "(select ?age)"
                , "(order-by ?age)"
                ] (List [Object (Map.singleton "age" (Integer age)) | age <- [18, 20, 21]])

        it "combines symbolic enumerations with union and difference" \db -> do
            loadJobs db
            check db jobs
                [ "(jobs :id ?id :status ?state)"
                , "(valid? Eligible ?state)"
                , "(select ?state)"
                , "(order-by ?id)"
                ] (List [Object (Map.singleton "state" (Symbol state)) | state <- ["new", "paid"]])

        it "treats a NULL status as void and makes negated validity total" \db -> do
            loadJobs db
            check db jobs
                [ "(jobs :id ?id :status ?state)"
                , "(not (valid? Status ?state))"
                , "(select ?id)"
                , "(order-by ?id)"
                ] (List [Object (Map.singleton "id" (Integer n)) | n <- [4, 5]])
            check db jobs
                [ "(from j jobs)"
                , "(select (:ok (valid? (union Void Status) j.status)))"
                , "(order-by j.id)"
                ] (flags [True, True, True, False, True])

        it "skips numeric refinements for a symbol and supports complement" \db -> do
            loadJobs db
            let declarations = jobs <>
                    [ "(def (positive? x) (> x 0))"
                    , "(type Positive (intersection Integer positive?))"
                    , "(type Allowed (union Positive Status))"
                    ]
            check db declarations
                [ "(from j jobs)"
                , "(select (:ok (valid? (complement Allowed) j.status)))"
                , "(order-by j.id)"
                ] (flags [False, False, False, True, True])

        it "distinguishes a literal void from a NULL returned by a predicate" \db -> do
            loadJobs db
            let declarations = jobs <> ["(def (enabled? flag) flag)"]
            check db declarations
                [ "(from j jobs)"
                , "(valid? Void void)"
                , "(select (:ok (not (valid? enabled? j.enabled))))"
                , "(order-by j.id)"
                ] (flags [True, False, False, True, True])

        it "keeps Bool distinct from Integer despite SQLite's shared storage" \db -> do
            loadJobs db
            check db jobs
                [ "(jobs :id ?id :enabled ?enabled)"
                , "(select (:ok (and (valid? Bool ?enabled) (not (valid? Integer ?enabled)))))"
                , "(order-by ?id)"
                ] (flags [True, True, True, False, True])

check :: SQLite.Database -> [Text] -> [Text] -> Expr -> Expectation
check db declarations clauses =
    evaluateWith [("db", database db)] (program (declarations <> ["(run db (query"] <> clauses <> ["))"]))

flags :: [Bool] -> Expr
flags values = List [Object (Map.singleton "ok" (Bool value)) | value <- values]

channel :: Int -> Int -> Expr
channel device index = Object (Map.fromList [("device", Integer device), ("index", Integer index)])

loadChannels :: SQLite.Database -> IO ()
loadChannels db = do
    SQLite.exec db "CREATE TABLE devices (id INTEGER, channels INTEGER)"
    SQLite.exec db "CREATE TABLE channels (device_id INTEGER, \"index\" INTEGER)"
    SQLite.exec db "INSERT INTO devices VALUES (1, 2), (2, 1)"
    SQLite.exec db "INSERT INTO channels VALUES (1, 0), (1, 1), (1, 2), (1, 3), (2, 1), (2, 2)"

channels :: [Text]
channels =
    [ "(def (between? low high x) (and (>= x low) (<= x high)))"
    , "(type (Range low high) (intersection Integer (between? low high)))"
    , "(type (ChannelIndex count) (Range 1 count))"
    , "(type Device (:id Integer :channels Integer))"
    , "(type Channel (:device_id Integer :index Integer))"
    , "(def devices (table 'devices Device))"
    , "(def channels (table 'channels Channel))"
    ]

loadJobs :: SQLite.Database -> IO ()
loadJobs db = do
    SQLite.exec db "CREATE TABLE jobs (id INTEGER, status TEXT, enabled INTEGER)"
    SQLite.exec db "INSERT INTO jobs VALUES (1, 'new', 0), (2, 'paid', 1), (3, 'cancelled', 1), \
        \(4, 'unknown', NULL), (5, NULL, 0)"

jobs :: [Text]
jobs =
    [ "(type Pending 'new)"
    , "(type Closed 'paid 'cancelled)"
    , "(type Cancelled 'cancelled)"
    , "(type Status (union Pending Closed))"
    , "(type Eligible (difference Status Cancelled))"
    , "(type Job (:id Integer :status (union Symbol Void) :enabled (union Bool Void)))"
    , "(def jobs (table 'jobs Job))"
    ]
