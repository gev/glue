module Types.Search.Kanren (kanren) where

import Data.List (permutations)
import Logic.Kanren qualified as K
import Types.Search.Query

kanren :: Engine
kanren (Query n fields goals) = do
    K.KStruct 0 items <- K.runKanren maxBound $ \answer ->
        K.conj (map compile goals <> [K.eq answer (K.KStruct 0 variables)])
    traverse readCell items
  where
    variables = map variable [0 .. n * length fields - 1]
    variable i = K.KVar (i + 1)
    compile (Permute ids) = compile (Table ids (permutations [1..n]))
    compile (Table ids rows) = K.disj [K.conj (zipWith bind ids row) | row <- rows]
    bind i x = K.eq (variable i) (K.KAtom x)
    readCell (K.KAtom x) = [x]
    readCell _ = []
