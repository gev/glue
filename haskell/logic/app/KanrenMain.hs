module KanrenMain (main) where

import Glue.Lib.Builtin (builtin)
import GlueRunner (runGlueFile)
import Logic.Glue.Lib.Kanren (kanren)
import Logic.Glue.Lib.Relational (relational)

main :: IO ()
main = do
    putStrLn "Kanren backend, relations defined in Glue:"
    runGlueFile "einstein.glue" [relational, kanren, builtin]
