{- | Relational goals independent of Glue and of any particular solver.

The constructors describe equality, disequality, conjunction, and
disjunction. A backend interprets this tree using its own search engine.
-}
module Logic.Relational.Goal (GoalExpr (..)) where

import Logic.Relational.Term (TermRef)

data GoalExpr
    = EqualExpr TermRef TermRef
    | DifferentExpr TermRef TermRef
    | ConjunctionExpr [GoalExpr]
    | DisjunctionExpr [GoalExpr]
    deriving stock (Eq, Show)
