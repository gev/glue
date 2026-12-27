{- | Goals are proof obligations: formulas the resolver must establish.

A query is represented as a list of goals and interpreted conjunctively, so
every goal must succeed. In a Horn clause body the same list means that the
head follows when all listed conditions hold. The resolver handles calls by
resolution against clauses and equality goals by unification.
-}
module Logic.Prolog.Goal (
    Goal (..),
    call,
    equal,
)
where

import Logic.Prolog.Predicate (Predicate (..))
import Logic.Prolog.Term (Term)

data Goal symbol
    = -- | Prove an atomic relation by finding a matching clause and proving its body.
      Call (Predicate symbol)
    | -- | Require two terms to denote the same object; success may bind variables.
      Unify (Term symbol) (Term symbol)
    | -- | Permute a finite list encoded with the given cons and nil symbols.
      Permute symbol symbol (Term symbol) (Term symbol)
    | -- | Find an element in the known spine of a list.
      Member symbol symbol (Term symbol) (Term symbol)
    deriving stock (Eq, Show)

-- | State a relation call as a proof obligation.
call :: symbol -> [Term symbol] -> Goal symbol
call name = Call . Predicate name

{- | State equality between two terms as a proof obligation. This does not
compare evaluated host-language values; it asks unification to find a
substitution making the logical terms identical.
-}
equal :: Term symbol -> Term symbol -> Goal symbol
equal = Unify
