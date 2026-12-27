{- | Predicates are atomic formulas: statements formed by applying a relation
symbol to terms.

Predicates are logically distinct from function symbols, although this
minimal representation uses the same caller-supplied symbol type for both.
For example, @connected(a, b)@ is a predicate that may be true or false in a
model. In contrast, a term such as @link(a, b)@ denotes an object and is not
itself a truth-valued statement. Predicate identity consists of its symbol
and arity.
-}
module Logic.Prolog.Predicate (
    Predicate (..),
    predicate,
)
where

import Logic.Prolog.Term (Term)

data Predicate symbol
    = -- | The relation symbol and ordered terms that make up an atomic statement.
      Predicate symbol [Term symbol]
    deriving stock (Eq, Show)

-- | Build an atomic formula from a relation symbol and its ordered arguments.
predicate :: symbol -> [Term symbol] -> Predicate symbol
predicate = Predicate
