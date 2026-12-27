{- | Identities for variables in first-order formulas.

A variable is a logical placeholder, not a value from the domain. Its name
is only a convenient way to say that several occurrences refer to the same
unknown. Variable names are scoped by a clause or query.
-}
module Logic.Prolog.Variable (Variable (..)) where

data Variable
    = -- | A source-level name, shared by matching occurrences in one clause or query.
      NamedVariable String
    | -- | A solver-generated identity used to standardize a clause apart at each invocation.
      FreshVariable Int
    deriving stock (Eq, Ord, Show)
