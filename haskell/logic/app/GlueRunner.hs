module GlueRunner (runGlueFile) where

import Data.Text.IO qualified as TIO
import System.Directory (doesFileExist)
import Glue.Compile (compile)
import Glue.Eval (Eval, eval, runEvalSimple)
import Glue.IR (IR)
import Glue.Module (ModuleInfo, envFromModules)
import Glue.Parse (parseGlue)
import Paths_logic (getDataFileName)

runGlueFile :: FilePath -> [ModuleInfo Eval] -> IO ()
runGlueFile sourceName modules = do
    installedSourcePath <- getDataFileName sourceName
    sourcePath <-
        firstExisting
            [ installedSourcePath
            , "haskell/logic/" <> sourceName
            , sourceName
            ]
    source <- TIO.readFile sourcePath
    case parseGlue source of
        Left parseError -> fail $ "Could not parse " <> sourceName <> ": " <> show parseError
        Right ast -> do
            let expression = compile ast :: IR Eval
                environment = envFromModules modules
            result <- runEvalSimple (eval expression) environment
            case result of
                Left runtimeError -> fail $ "Could not evaluate " <> sourceName <> ": " <> show runtimeError
                Right (value, _) -> print value

firstExisting :: [FilePath] -> IO FilePath
firstExisting [] = fail "Could not find requested Glue source file"
firstExisting (path : rest) = do
    exists <- doesFileExist path
    if exists then pure path else firstExisting rest
