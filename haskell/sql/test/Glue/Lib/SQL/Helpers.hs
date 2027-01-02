module Glue.Lib.SQL.Helpers (evaluate, evaluateWith, rejects, rejectsWith, program, withDatabase) where

import Control.Exception (bracket)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite3 qualified as SQLite
import Glue.Compile (compile)
import Glue.Eval (eval, runEvalSimple)
import Glue.Lib.Bool (bool)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.List (list)
import Glue.Lib.Math.Arithmetic (arithmetic)
import Glue.Lib.SQL (sql)
import Glue.Lib.Types (types)
import Glue.Lib.Types.Value (Expr)
import Glue.Module (envFromModules, nativeModule)
import Glue.Parse (parseGlue)
import Test.Hspec

program :: [Text] -> Text
program forms = Text.unlines (["(do"] <> forms <> [")"])

withDatabase :: (SQLite.Database -> IO a) -> IO a
withDatabase = bracket (SQLite.open ":memory:") SQLite.close

evaluate :: Text -> Expr -> Expectation
evaluate = evaluateWith []

evaluateWith :: [(Text, Expr)] -> Text -> Expr -> Expectation
evaluateWith bindings source expected = check bindings source \case
    Left err -> expectationFailure err
    Right value -> value `shouldBe` expected

rejects :: Text -> String -> Expectation
rejects = rejectsWith []

rejectsWith :: [(Text, Expr)] -> Text -> String -> Expectation
rejectsWith bindings source message = check bindings source \case
    Left err -> err `shouldContain` message
    Right value -> expectationFailure ("Expected " <> message <> ", got " <> show value)

-- Parser failures must never count as a successful negative runtime test.
check :: [(Text, Expr)] -> Text -> (Either String Expr -> Expectation) -> Expectation
check bindings source verify = case parseGlue source of
    Left err -> expectationFailure (show err)
    Right ast -> do
        let test = nativeModule "test" bindings
            env = envFromModules [test, builtin, bool, list, arithmetic, types, sql]
        runEvalSimple (eval (compile ast)) env >>= \case
            Left err -> verify (Left (show err))
            Right (value, _) -> verify (Right value)
