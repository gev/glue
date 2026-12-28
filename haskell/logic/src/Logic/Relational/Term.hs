{- | Terms in the backend-independent relational language.

Variables carry an identity and a display name. Values are opaque domain
symbols; this module does not interpret their meaning.
-}
module Logic.Relational.Term (TermRef (..)) where

import Data.Text (Text)

data TermRef
    = VariableRef Int Text
    | ValueRef Text
    | ListRef [TermRef]
    | ConsRef TermRef TermRef
    deriving stock (Eq, Ord, Show)
