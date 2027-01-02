module Glue.Lib.SQL.Term (Term (..), columnTerm, combine) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Glue.Lib.SQL.Fragment (Fragment (..))
import Glue.Lib.SQL.Value (Field (..), nullableField)
import Glue.Lib.SQL.Variable (Column (..))

-- Track references outside aggregates so SQLite cannot silently pick
-- an arbitrary row when a projection is missing a GROUP BY key.
data Term = Term
    { code :: Fragment
    , field :: Field
    , columns :: Set Text
    , aggregated :: Bool
    }

columnTerm :: Column -> Term
columnTerm (Column ref field) = Term ref field (Set.singleton ref.sqlText) False

combine :: Fragment -> Field -> [Term] -> Term
combine sql field terms = Term sql result references hasAggregate
  where
    result = if any (.field.nullable) terms then nullableField field else field
    references = foldMap columns terms
    hasAggregate = any aggregated terms
