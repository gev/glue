module Logic.Glue.Lib.Relational (relational) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.Relational.All (allGoals)
import Logic.Glue.Lib.Relational.Any (anyGoal)
import Logic.Glue.Lib.Relational.Different (different)
import Logic.Glue.Lib.Relational.Equal (equal)
import Logic.Glue.Lib.Relational.Atom (atom)
import Logic.Glue.Lib.Relational.Var (var)
import Logic.Glue.Lib.Relational.Wildcard (wildcard)

relational :: ModuleInfo Eval
relational =
    nativeModule
        "logic.glue.lib.relational"
        [ ("var", var)
        , ("_", wildcard)
        , ("atom", atom)
        , ("equal", equal)
        , ("different", different)
        , ("all", allGoals)
        , ("any", anyGoal)
        ]
