{- | Opaque host value used to represent domain symbols in typedKanren.

The typedKanren package requires values stored in logic terms to have a
'Logical' instance. This wrapper keeps domain symbols as text without giving
the solver domain-specific knowledge.
-}
module Logic.TypedKanren.Atom (LogicAtom (..)) where

import Data.Text (Text)
import Kanren.Core (Logical)

newtype LogicAtom = LogicAtom Text
    deriving stock (Eq, Ord, Show)

instance Logical LogicAtom
