module TypedKanrenMain (main) where

import Glue.Lib.Builtin (builtin)
import GlueRunner (runGlueFile)
import Logic.Glue.Lib.Relational (relational)
import Logic.Glue.Lib.TypedKanren (typedKanren)

main :: IO ()
main = do
    putStrLn "typedKanren backend, relations defined in Glue:"
    runGlueFile "einstein-kanren.glue" [relational, typedKanren, builtin]
