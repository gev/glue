module PrologMain (main) where

import Glue.Lib.Builtin (builtin)
import Logic.Glue.Lib.Prolog (prolog)
import GlueRunner (runGlueFile)

main :: IO ()
main = runGlueFile "einstein-prolog.glue" [prolog, builtin]
