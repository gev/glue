module Logic.Glue.Lib.Kanren (kanren) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.Kanren.Solve (solve)

kanren :: ModuleInfo Eval
kanren =
    nativeModule
        "logic.glue.lib.kanren"
        [("solve", solve)]
