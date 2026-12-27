{- | First-order terms: the expressions that denote objects in a logical domain.

An atom is a constant. A structure is a function symbol applied to an
ordered list of argument terms. A variable is a placeholder that may be
bound by unification. Terms are finite syntax trees, not evaluated host
values. For instance, @sensor(room1)@ is a term if @sensor@ is a function
symbol and @room1@ is an atom. Terms are the arguments inside predicates; by
themselves, they are not statements that can be true or false.
-}
module Logic.Prolog.Term (
  Variable,
  Term (..),
  var,
  atom,
  struct,
  closed,
  open,
)
where

import Logic.Prolog.Variable (Variable (..))

data Term symbol
  = -- | An unknown term that unification may bind to another term.
    Var Variable
  | -- | A domain constant with no arguments, such as @room1@ or @red@.
    Atom symbol
  | -- | A function symbol applied to ordered argument terms, such as @sensor(room1)@.
    Struct symbol [Term symbol]
  | Sequence [Term symbol] (Maybe (Term symbol))
  deriving stock (Eq, Show)

{- | Represent a logical variable by a readable name. Equal names identify
the same unknown within a clause or query; the spelling does not constrain
what value the variable may take.
-}
var :: String -> Term symbol
var = Var . NamedVariable

-- | Represent a constant: a term naming one particular domain object.
atom :: symbol -> Term symbol
atom = Atom

{- | Represent a structured term. The symbol identifies the constructor and
the list gives its ordered arguments; unification requires matching symbols
and argument counts before comparing those arguments.
-}
struct :: symbol -> [Term symbol] -> Term symbol
struct = Struct

-- | A complete list, including the empty list.
closed :: [Term symbol] -> Term symbol
closed xs = Sequence xs Nothing

-- | Prefix a logical tail. Merge list segments as tails become known.
open :: [Term symbol] -> Term symbol -> Term symbol
open [] t = t
open xs (Sequence ys t) = Sequence (xs ++ ys) t
open xs t = Sequence xs (Just t)
