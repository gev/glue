{-# LANGUAGE TypeFamilies #-}

-- | The typed engine unifies atoms and nested lists, including variables
-- inside a list whose values are supplied by later goals.
module Logic.TypedKanren.Atom (LogicAtom (..), Datum (..), LogicDatum (..)) where

import Data.Text (Text)
import GHC.Generics (Generic)
import Kanren.Core (Logical (..), Term)
import Kanren.GenericLogical
import Kanren.LogicalBase ()

newtype LogicAtom = LogicAtom Text
    deriving stock (Eq, Ord, Show)

instance Logical LogicAtom

data Datum = Atom LogicAtom | Empty | Pair Datum Datum
    deriving stock (Eq, Show, Generic)

data LogicDatum = AtomTerm (Term LogicAtom) | EmptyTerm | PairTerm (Term Datum) (Term Datum)
    deriving stock (Generic)

instance Logical Datum where
    type Logic Datum = LogicDatum
    unify = genericUnify
    walk = genericWalk
    occursCheck = genericOccursCheck
    inject = genericInject
    extract = genericExtract
