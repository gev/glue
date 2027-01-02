module Glue.Lib.SQL.Run (database, run, runImpl) where

import Control.Exception (Handler (..), IOException, catches, displayException)
import Control.Monad (unless, zipWithM)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding.Error (UnicodeException)
import Database.SQLite3 qualified as SQLite
import Glue.Eval (Eval, liftIO)
import Glue.IR (IR (..), extractValue, hostValue)
import Glue.Lib.SQL.Fragment (Fragment (..))
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr, Scalar (..), accepts)

-- The host owns the connection and determines its lifetime and access mode.
database :: SQLite.Database -> Expr
database = NativeValue . hostValue

run :: Expr
run = NativeFunc runImpl

runImpl :: Expr -> Eval Expr
runImpl (NativeValue value) | Just db <- extractValue value =
    pure (NativeFunc (runQuery db))
runImpl _ = failure "Expected a SQLite database"

runQuery :: SQLite.Database -> Expr -> Eval Expr
runQuery db (NativeValue value) | Just (CreateTable sql) <- extractValue value = do
    result <- liftIO (execute db sql.sqlText [])
    either failure (const (pure Void)) result
runQuery db arg = do
    Query{..} <- expectQuery arg
    bindings <- traverse encode statement.parameters
    result <- liftIO (execute db statement.sqlText bindings)
    rows <- either failure pure result
    List <$> traverse (decodeRow output) rows

type Row = [SQLite.SQLData]

execute :: SQLite.Database -> Text -> [SQLite.SQLData] -> IO (Either Text [Row])
execute db sql bindings = catches readRows handlers
  where
    readRows = SQLite.withStatement db sql \stmt -> do
        SQLite.bind stmt bindings
        Right <$> collect stmt []

    handlers =
        [ Handler \(err :: SQLite.SQLError) -> pure (Left (SQLite.sqlErrorDetails err))
        , Handler \(err :: IOException) -> pure (Left (Text.pack (displayException err)))
        , Handler \(err :: UnicodeException) -> pure (Left (Text.pack (displayException err)))
        ]

collect :: SQLite.Statement -> [Row] -> IO [Row]
collect stmt rows = SQLite.step stmt >>= \case
    SQLite.Done -> pure (reverse rows)
    SQLite.Row -> do
        row <- SQLite.columns stmt
        collect stmt (row : rows)

encode :: Expr -> Eval SQLite.SQLData
encode = \case
    Integer n -> pure (SQLite.SQLInteger (fromIntegral n))
    Float x -> pure (SQLite.SQLFloat x)
    Bool b -> pure (SQLite.SQLInteger (if b then 1 else 0))
    String s -> pure (SQLite.SQLText s)
    Symbol s -> pure (SQLite.SQLText s)
    Void -> pure SQLite.SQLNull
    _ -> failure "Expected a scalar SQL parameter"

decodeRow :: [(Text, Field)] -> Row -> Eval Expr
decodeRow fields values = do
    unless (length fields == length values) do
        failure "Unexpected SQLite column count"
    pairs <- zipWithM decodeField fields values
    pure (Object (Map.fromList pairs))

decodeField :: (Text, Field) -> SQLite.SQLData -> Eval (Text, Expr)
decodeField (name, field) value = do
    item <- case decode field value of
        Just item -> pure item
        Nothing -> failure ("Unexpected SQLite value for column " <> name)
    valid <- accepts field.schema item
    unless valid do
        failure ("Value does not satisfy the type of column " <> name)
    pure (name, item)

decode :: Field -> SQLite.SQLData -> Maybe Expr
decode field value = case (field.kind, value) of
    (_, SQLite.SQLNull) | field.nullable -> Just Void
    (Exact SBool, SQLite.SQLInteger 0) -> Just (Bool False)
    (Exact SBool, SQLite.SQLInteger 1) -> Just (Bool True)
    (Exact SSymbol, SQLite.SQLText s) -> Just (Symbol s)
    (Exact SString, SQLite.SQLText s) -> Just (String s)
    (Exact SFloat, SQLite.SQLInteger n) -> Just (Float (fromIntegral n))
    (Exact SInteger, SQLite.SQLInteger n) -> Just (Integer (fromIntegral n))
    (Exact SFloat, SQLite.SQLFloat n) -> Just (Float n)
    (Number, SQLite.SQLInteger n) -> Just (Integer (fromIntegral n))
    (Number, SQLite.SQLFloat n) -> Just (Float n)
    _ -> Nothing
