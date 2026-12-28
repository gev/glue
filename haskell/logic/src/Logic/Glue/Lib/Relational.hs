module Logic.Glue.Lib.Relational (relational) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.Relational.All (allGoals)
import Logic.Glue.Lib.Relational.Any (anyGoal)
import Logic.Glue.Lib.Relational.Delay (delay, member)
import Logic.Glue.Lib.Relational.Different (allDifferent, different)
import Logic.Glue.Lib.Relational.Equal (equal)
import Logic.Glue.Lib.Relational.Atom (atom)
import Logic.Glue.Lib.Relational.Permute (permute)
import Logic.Glue.Lib.Relational.Rule (rule)
import Logic.Glue.Lib.Relational.Var (var)
import Logic.Glue.Lib.Relational.Wildcard (wildcard)

relational :: ModuleInfo Eval
relational =
    nativeModule
        "logic.glue.lib.relational"
        [ ("var", var)
        , ("_", wildcard)
        , ("atom", atom)
        , ("member", member)
        , ("permute", permute)
        , ("all_different", allDifferent)
        , ("rule", rule)
        , ("delay", delay)
        , ("equal", equal)
        , ("different", different)
        , ("all", allGoals)
        , ("any", anyGoal)
        ]
