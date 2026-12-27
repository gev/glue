module Logic.Glue.Lib.TypedKanren (typedKanren) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.TypedKanren.Solve (solve)

typedKanren :: ModuleInfo Eval
typedKanren =
    nativeModule
        "logic.glue.lib.typed_kanren"
        [("solve", solve)]
