{- | Definite Horn clauses: the rule format that gives this kernel its
Prolog-like inference model.

A clause @head :- body1, ..., bodyN@ states that its head follows whenever
every body goal holds. Variables are implicitly universally quantified over
the entire clause. Operationally, a resolver may use the clause to replace a
call matching the head with the body goals. An empty body denotes a fact: a
head asserted without premises.
-}
module Logic.Prolog.Clause (
    Clause (..),
    fact,
    rule,
)
where

import Logic.Prolog.Goal (Goal)
import Logic.Prolog.Predicate (Predicate)

data Clause symbol
    = -- | A logical implication with one conclusion and zero or more premises.
      Clause
      { clauseHead :: Predicate symbol
    -- ^ The conclusion that this rule can establish.
      , clauseBody :: [Goal symbol]
    -- ^ The premises that must all be established before the head follows.
      }
    deriving stock (Eq, Show)

-- | Assert a predicate as a fact by constructing a clause with no premises.
fact :: Predicate symbol -> Clause symbol
fact headPredicate = Clause headPredicate []

-- | State an inference rule: the head follows when every body goal succeeds.
rule :: Predicate symbol -> [Goal symbol] -> Clause symbol
rule = Clause
