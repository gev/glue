{- | Public facade for the pure relational-search kernel.

The implementation is divided into term, substitution, unification, goal,
and search modules. This module keeps the original compact import path.
-}
module Logic.Kanren
    ( Term (..)
    , Goal
    , eq
    , neq
    , fresh
    , conj
    , disj
    , delay
    , runKanren
    , reify
    )
where

import Logic.Kanren.Goal (Goal, conj, delay, disj, eq, fresh, neq)
import Logic.Kanren.Search (runKanren)
import Logic.Kanren.Substitution (reify)
import Logic.Kanren.Term (Term (..))
