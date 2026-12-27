{- | An ordered collection of clauses.

The declarative meaning is the set of conclusions licensed by all clauses.
The list order is operational: this resolver tries earlier clauses first,
which affects answer order and, with depth-first search, whether a later
answer is reached at all.
-}
module Logic.Prolog.Program (
    Program (..),
    program,
)
where

import Logic.Prolog.Clause (Clause)

newtype Program symbol
    = -- | The knowledge base against which a query is proved.
      Program
      { programClauses :: [Clause symbol]
    -- ^ The available facts and rules, in the order the resolver explores them.
      }
    deriving stock (Eq, Show)

-- | Build the knowledge base from facts and inference rules in search order.
program :: [Clause symbol] -> Program symbol
program = Program
