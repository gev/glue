module Logic.Glue.Lib.Prolog (prolog) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.Prolog.Equal (equal)
import Logic.Glue.Lib.Prolog.Program (program)
import Logic.Glue.Lib.Prolog.Rule (rule)
import Logic.Glue.Lib.Prolog.Solve (solve)
import Logic.Glue.Lib.Prolog.Term (member, permute)

-- | All core logic constructors and the solver entry point.
prolog :: ModuleInfo Eval
prolog =
    nativeModule
        "logic.glue.lib.prolog"
        [ ("permute", permute)
        , ("member", member)
        , ("equal", equal)
        , ("rule", rule)
        , ("program", program)
        , ("solve", solve)
        ]
