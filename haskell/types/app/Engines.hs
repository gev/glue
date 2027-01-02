module Main (main) where

import Control.Monad (forM_, unless)
import Glue.IR (IR (..), objectLookup)
import Glue.Parse (parseGlue)
import Types.Search.Run (engines, runExamples, runQuery, evaluateQuery)
import Data.Either (isLeft)

main :: IO ()
main = do
    checkPlanning
    runExamples

checkPlanning :: IO ()
checkPlanning = do
    let query body = "(do (type Color 'red 'blue) (type Row (:color Color)) " <> body <> ")"
        cases =
            [ ("(solve Row (permute color))", 2)
            , ("(solve-planned Row)", 2)
            , ("(solve-planned Row (at 1 (Row :color 'red)) (at 2 (Row :color 'red)))", 0)
            , ("(solve-planned Row (offset 1 (Row :color 'blue) (Row :color 'red)))", 1)
            ]
    forM_ engines \(name, engine) -> do
        let mixed = "(do (type A 1 2) (type B 2 3) (type Excluded 3) "
                 <> "(type N (intersection Integer (difference (union A B) Excluded))) "
                 <> "(type Label \"a\" \"b\") (type Pair (:n N :label Label)) "
                 <> "(def rows (head (solve-planned Pair (at 1 (Pair :n 2 :label \"a\"))))) "
                 <> "(valid? (List Pair) rows))"
        astMixed <- either (fail . show) pure (parseGlue mixed)
        resultMixed <- runQuery name engine astMixed
        unless (resultMixed == Bool True) do
            fail "Invalid typed rows"
        forM_ cases \(body, count) -> do
            ast <- either (fail . show) pure (parseGlue (query body))
            runQuery name engine ast >>= \case
                List xs | length xs == count -> pure ()
                value -> fail (show body <> " returned " <> show value)
        let profile body = do
                ast <- either (fail . show) pure (parseGlue (query ("(explain " <> body <> ")")))
                runQuery name engine ast
        manual <- profile "(solve Row (permute color) (at 1 (Row :color 'blue)))"
        planned <- profile "(solve-planned Row (at 1 (Row :color 'blue)))"
        let counts (List steps) = traverse (objectLookup "remaining") steps
            counts _ = Nothing
        let manualOK = counts manual == Just [Integer 2, Integer 1]
            plannedOK = counts planned == Just [Integer 1, Integer 1]
        unless (manualOK && plannedOK) do
            fail "Incorrect prefix counts"
        forM_ ["(do (type Open (:n Integer)) (solve-planned Open))", "(solve Row)", "(solve-planned Row (permute color))",
               "(solve-planned Row (Row :color 'green))"] \body -> do
            ast <- either (fail . show) pure (parseGlue (query body))
            result <- isLeft <$> evaluateQuery name engine ast
            unless result do
                fail ("Expected an error for " <> show body)
