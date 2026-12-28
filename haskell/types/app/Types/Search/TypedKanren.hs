module Types.Search.TypedKanren (typedKanren) where

import Control.Monad (replicateM)
import Data.List (permutations)
import Data.Maybe (mapMaybe)
import Kanren.LogicalBase (LogicList (..))
import Kanren.Core (Term (..), extract', inject')
import Kanren.Goal (Goal, (===), conjMany, disjMany, fresh, run)
import Types.Search.Query

typedKanren :: Engine
typedKanren (Query n fields goals) = mapMaybe extract' (run search)
  where
    search :: Term [Int] -> Goal ()
    search answer = do
        cells <- replicateM (n * length fields) fresh
        let compile (Permute ids) = compile (Table ids (permutations [1..n]))
            compile (Table ids rows) =
                disjMany [conjMany (zipWith bind ids row) | row <- rows]
            bind i x = cells !! i === inject' x
        conjMany (map compile goals)
        answer === foldr cons nil cells
    cons x xs = Value (LogicCons x xs)
    nil = Value LogicNil
