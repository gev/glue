module Main (main) where

import Control.Monad (forM, forM_, unless)
import Data.Text.IO qualified as T
import Glue.Compile (compile)
import Glue.Eval (eval, runEvalSimple)
import Glue.IR (IR (..), objectLookup)
import Glue.Lib.List (list)
import Glue.Lib.Builtin (builtin)
import Glue.Module (envFromModules, nativeModule)
import Glue.Parse (parseGlue)
import Paths_types (getDataFileName)
import Types.Glue.Lib.Select (select)
import Types.Glue.Lib.Solve (solve)
import Types.Glue.Lib.Types (types)
import Types.Search.Kanren (kanren)
import Types.Search.Prolog (prolog)
import Types.Search.TypedKanren (typedKanren)

main :: IO ()
main = do
    source <- getDataFileName "einstein.glue" >>= T.readFile
    ast <- either (fail . show) pure (parseGlue source)
    let engines = [("prolog", prolog), ("kanren", kanren), ("typedKanren", typedKanren)]
    results <- forM engines $ \(name, engine) -> do
        let search = nativeModule name [("solve", solve engine), ("select", select)]
        result <- runEvalSimple (eval (compile ast)) (envFromModules [types, search, builtin, list])
        case result of
            Left err -> fail (show err)
            Right (value, _) -> do
                T.putStrLn name
                print value
                pure value
    forM_ results $ \value -> do
        unless (objectLookup "water_drinker" value == Just (Symbol "norwegian")
                && objectLookup "zebra_owner" value == Just (Symbol "german")) $
            fail "Incorrect water drinker or zebra owner"
        case objectLookup "solutions" value of
            Just (List [List rows]) | length rows == 5 -> pure ()
            _ -> fail "Expected a unique solution with five houses"
    case results of
        [a,b,c] | a == b && b == c -> pure ()
        _ -> fail "The engines returned different solutions"
