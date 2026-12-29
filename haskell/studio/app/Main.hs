-- | Command-line entry for the packaged project or a user-selected Glue entry module.
module Main (main) where

import Control.Monad (unless)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Glue.IR (IR (List))
import Report (renderReport, renderQuery)
import Lighting (runLighting, runQuery, runConnections)
import System.Environment (getArgs)
import System.Exit (exitFailure)

-- | With no argument, run the root main module. A single path selects an alternative entry. The
-- CLI accepts either a list of failures or the structured project report. A nonempty failure
-- list or any violation sets a failing exit status. Missing catalog values are printed without
-- changing that status.
main :: IO ()
main = do
    args <- getArgs
    let usage = "Usage: studio [main.glue|connections] | studio (relay|breaker|load|wire|trace) ID"
    case args of
        [] -> validate "main.glue"
        ["--help"] -> putStrLn usage
        ["connections"] -> runConnections >>= display "wire"
        [path] -> validate path
        [command, tag] | command `elem` ["relay", "breaker", "load", "wire", "trace"] -> do
            let verb = T.pack command
            runQuery verb (T.pack tag) >>= display verb
        _ -> fail usage
  where
    display command (List rows) = T.putStr (renderQuery command rows)
    display _ _ = fail "Expected query rows"

-- | Reports and regression suites share the original validation exit status.
validate :: FilePath -> IO ()
validate path = do
    value <- runLighting path
    case value of
        -- A test-style entry returns an empty list on success. Preserve each diagnostic object
        -- when a case fails.
        List issues -> do
            mapM_ print issues
            unless (null issues) exitFailure
            putStrLn "OK"
        -- The renderer returns both the status and the text. Printing before exiting makes the
        -- complete report available on failure.
        report -> case renderReport report of
            Just (ok, output) -> do
                T.putStr output
                unless ok exitFailure
            Nothing -> fail ("Expected a report or list of issues, got " ++ show report)
