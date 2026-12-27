{- | Search state carried through relational goal evaluation.

It stores the next fresh-variable identity, the current substitution, and
the pending disequality constraints.
-}
module Logic.Kanren.State (State (..)) where

import Logic.Kanren.Substitution (Substitution)
import Logic.Kanren.Term (Term)

data State symbol = State
    { stateNextVariable :: Int
    , stateSubstitution :: Substitution symbol
    , stateDisequalities :: [(Term symbol, Term symbol)]
    }
