module Types.Search.Run (runExamples, runQuery, engines, evaluateQuery) where

import Control.Monad (forM, forM_, unless)
import Data.Text (Text)
import Data.Text.IO qualified as T
import Glue.AST (AST)
import Glue.Compile (compile)
import Glue.Eval (Eval, eval, runEvalSimple)
import Glue.IR (IR (..), objectLookup)
import Glue.Lib.List (list)
import Glue.Lib.Builtin (builtin)
import Glue.Module (envFromModules, nativeModule)
import Glue.Parse (parseGlue)
import Paths_types (getDataFileName)
import Types.Glue.Lib.Select (select)
import Types.Glue.Lib.Solve (solve)
import Types.Glue.Lib.SolvePlanned (solvePlanned)
import Types.Glue.Lib.Explain (explain)
import Glue.Lib.Types (types)
import Types.Search.Query (Engine)
import Types.Search.Kanren (kanren)
import Types.Search.Prolog (prolog)
import Types.Search.TypedKanren (typedKanren)

runExamples :: IO ()
runExamples = do
    manual <- runFile "einstein.glue"
    planned <- runFile "einstein-planned.glue"
    unless (manual == planned) do
        fail "Manual and planned searches disagree"
  where
    runFile file = do
        putStrLn file
        source <- getDataFileName file >>= T.readFile
        ast <- either (fail . show) pure (parseGlue source)
        results <- forM engines \(name, engine) -> do
            T.putStrLn name
            value <- runQuery name engine ast
            print value
            pure value
        verify results
    verify results = do
        forM_ results \value -> do
            let drinker = objectLookup "water_drinker" value
                owner = objectLookup "zebra_owner" value
            unless (drinker == Just (Symbol "norwegian") && owner == Just (Symbol "german")) do
                fail "Incorrect water drinker or zebra owner"
            case objectLookup "solutions" value of
                Just (List [List rows]) | length rows == 5 -> pure ()
                _ -> fail "Expected a unique solution with five houses"
        case results of
            [a,b,c] | a == b && b == c -> pure a
            _ -> fail "The engines returned different solutions"


engines :: [(Text, Engine)]
engines = [("prolog", prolog), ("kanren", kanren), ("typedKanren", typedKanren)]

runQuery :: Text -> Engine -> AST -> IO (IR Eval)
runQuery name engine ast = do
    result <- evaluateQuery name engine ast
    either fail pure result

evaluateQuery :: Text -> Engine -> AST -> IO (Either String (IR Eval))
evaluateQuery name engine ast = do
    let search = nativeModule name
            [ ("solve", solve engine)
            , ("solve-planned", solvePlanned engine)
            , ("explain", explain)
            , ("select", select)
            ]
    result <- runEvalSimple (eval (compile ast)) (envFromModules [types, search, builtin, list])
    pure (either (Left . show) (Right . fst) result)
