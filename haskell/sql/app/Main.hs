module Main (main) where

import Control.Exception (bracket, handle)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import Database.SQLite3 qualified as SQLite
import Glue.Compile (compile)
import Glue.Env (defineVar)
import Glue.Eval (eval, runEvalSimple)
import Glue.Eval.Error (prettyShow)
import Glue.Lib.Bool (bool)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.List (list)
import Glue.Lib.Math.Arithmetic (arithmetic)
import Glue.Lib.SQL (sql)
import Glue.Lib.SQL.Run (database)
import Glue.Lib.Types (types)
import Glue.Module (envFromModules)
import Glue.Parse (parseGlue)
import Paths_sql (getDataFileName)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = handle databaseError do
    getArgs >>= \case
        [] -> bracket (SQLite.open ":memory:") SQLite.close runDemo
        [path, file] -> bracket (openReadOnly path) SQLite.close \db -> runFile db file
        _ -> die "Usage: sql [DATABASE FILE.glue]"
  where
    databaseError :: SQLite.SQLError -> IO ()
    databaseError = die . show

openReadOnly :: FilePath -> IO SQLite.Database
openReadOnly path = SQLite.open2 (Text.pack path) [SQLite.SQLOpenReadOnly] SQLite.SQLVFSDefault

runFile :: SQLite.Database -> FilePath -> IO ()
runFile db file = do
    source <- TextIO.readFile file
    ast <- either (die . show) pure (parseGlue source)
    let modules = [builtin, bool, list, arithmetic, types, sql]
        env = defineVar "db" (database db) (envFromModules modules)
    runEvalSimple (eval (compile ast)) env >>= \case
        Left err -> die (Text.unpack (prettyShow err))
        Right (value, _) -> print value

runDemo :: SQLite.Database -> IO ()
runDemo db = do
    SQLite.exec db demo
    file <- getDataFileName "lighting.glue"
    runFile db file

demo :: Text
demo =
    Text.unlines
        [ "CREATE TABLE rooms (id INTEGER PRIMARY KEY, name TEXT);"
        , "CREATE TABLE devices (id INTEGER PRIMARY KEY, room_id INTEGER);"
        , "CREATE TABLE channels (device_id INTEGER, kind TEXT, power REAL);"
        , "INSERT INTO rooms VALUES (1, 'Kitchen'), (2, 'Hall');"
        , "INSERT INTO devices VALUES (10, 1), (11, 1), (12, 2);"
        , "INSERT INTO channels VALUES (10, 'lighting', 7.5), (11, 'lighting', 12.0),"
        , "    (12, 'lighting', 6.0), (12, 'heating', 250.0);"
        ]
