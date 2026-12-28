module Main (main) where

import Control.Monad (forM_, unless)
import Data.Text (Text)
import Data.Text.IO qualified as T
import Glue.IR (IR (..), objectLookup)
import Paths_types (getDataFileName)
import Glue.Compile (compile)
import Glue.Eval (eval, runEvalSimple)
import Glue.Lib.Builtin (builtin)
import Glue.Module (envFromModules)
import Glue.Parse (parseGlue)
import Types.Glue.Lib.Types (types)

main :: IO ()
main = do
    sourceFile <- getDataFileName "catalog.glue"
    catalog <- T.readFile sourceFile >>= run
    case catalog of
        Right (value, _) | Just (List rows) <- objectLookup "rows" value,
                            length rows == 5,
                            map (objectLookup "position") rows == map (Just . Integer) [1..5] -> pure ()
        Left err -> fail (show err)
        _ -> fail "Expected five houses in position order"
    forM_ examples $ \(source, expected) -> do
        result <- run source
        case result of
            Left err -> fail (show source <> " failed with " <> show err)
            Right (value, _) -> unless (show value == expected) $
                fail (show source <> " expected " <> expected <> ", got " <> show value)
    forM_ invalid $ \source -> do
        result <- run source
        case result of
            Left _ -> pure ()
            Right _ -> fail ("Unexpected success for " <> show source)
  where
    run source = do
        ast <- either (fail . show) pure (parseGlue source)
        runEvalSimple (eval (compile ast)) (envFromModules [builtin, types])

examples :: [(Text, String)]
examples =
    [ ("(do (type Color red blue) (Color red))", "red")
    , ("(do (type Color red blue) (describe Color))", "(red blue)")
    , ("(do (type Color red blue) (valid? Color 'green))", "false")
    , ("(do (type Point (:x Number :y Number)) (describe Point))", "(:x Number :y Number)")
    , ("(do (type Color red blue) (type House (:position Integer :color Color)) (House :position 1 :color red))", "(:color red :position 1)")
    , ("(do (type Color red blue) (type House (:color Color)) (def c 'blue) (House :color c))", "(:color blue)")
    , ("(do (type Point (:x Number :y Number)) (type Segment (:start Point :end Point)) (def s (Segment :start (Point :x 1 :y 2) :end (Point :x 3 :y 4))) s.start.x)", "1")
    , ("(do (type Point (:x Integer)) (valid? Point (:x 42)))", "true")
    , ("(do (type Point (:x Integer)) (valid? Point (:x 1.5)))", "false")
    , ("(do (type Color red blue) (type House (:color Color)) (type Color green yellow) (House :color red))", "(:color red)")
    ]

invalid :: [Text]
invalid =
    [ "(type Color red red)"
    , "(type Bad (:x Unknown))"
    , "(do (type Color red blue) (Color 'green))"
    , "(do (type Point (:x Integer :y Integer)) (Point :x 1))"
    , "(do (type Point (:x Integer)) (Point :x 1 :y 2))"
    , "(do (type Point (:x Integer)) (Point :x \"one\"))"
    , "(do (type Point (:x Integer)) (type Segment (:start Point)) (Segment :start (:x \"one\")))"
    ]
