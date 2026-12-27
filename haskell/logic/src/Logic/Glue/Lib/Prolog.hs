{- | Aggregate the per-function Glue bindings into one native module.

Each public Glue function has its own module, matching the layout of
@Glue.Lib.List@ and the other standard Glue libraries.
-}
module Logic.Glue.Lib.Prolog (prolog) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.Prolog.Atom (atom)
import Logic.Glue.Lib.Prolog.Call (call)
import Logic.Glue.Lib.Prolog.Equal (equal)
import Logic.Glue.Lib.Prolog.Fact (fact)
import Logic.Glue.Lib.Prolog.Predicate (predicate)
import Logic.Glue.Lib.Prolog.Program (program)
import Logic.Glue.Lib.Prolog.Rule (rule)
import Logic.Glue.Lib.Prolog.Solve (solve)
import Logic.Glue.Lib.Prolog.Struct (struct)
import Logic.Glue.Lib.Prolog.Symbols (symbols)
import Logic.Glue.Lib.Prolog.Term (goal, member, permute, term)
import Logic.Glue.Lib.Prolog.Var (var)
import Logic.Glue.Lib.Prolog.Wildcard (wildcard)

-- | All core logic constructors and the solver entry point.
prolog :: ModuleInfo Eval
prolog =
    nativeModule
        "logic.glue.lib.prolog"
        [ ("var", var)
        , ("_", wildcard)
        , ("atom", atom)
        , ("struct", struct)
        , ("symbols", symbols)
        , ("predicate", predicate)
        , ("goal", goal)
        , ("permute", permute)
        , ("member", member)
        , ("term", term)
        , ("call", call)
        , ("equal", equal)
        , ("fact", fact)
        , ("rule", rule)
        , ("program", program)
        , ("solve", solve)
        ]
