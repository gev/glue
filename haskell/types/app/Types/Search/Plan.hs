module Types.Search.Plan (plan, counts) where

import Control.Monad (foldM)
import Data.IntMap.Strict qualified as Map
import Data.IntSet qualified as Set
import Data.List (minimumBy, permutations)
import Data.Ord (comparing)
import Types.Search.Query

-- Select a goal for each prefix without enumerating its solutions.
-- Ties preserve source order. Every successful tuple binds all its cells.
plan :: Int -> [(a, Constraint)] -> [(a, Constraint)]
plan n = go Set.empty
  where
    go _ [] = []
    go bound remaining =
        let (index, step@(_, goal)) = minimumBy (comparing (score bound . snd . snd))
                (zip [0 :: Int ..] remaining)
            rest = take index remaining <> drop (index + 1) remaining
         in step : go (Set.union bound (Set.fromList (cells goal))) rest

    -- Estimate compatible rows using uniform, independent bound positions.
    -- A permutation has (n-k)! completions when k positions are distinct.
    score bound goal =
        let known = Set.size (Set.intersection bound (Set.fromList (cells goal)))
            factorial m = product [1 .. toInteger m]
         in case goal of
            Permute _ -> (fromInteger (factorial (n - known)) :: Rational, factorial n)
            Table _ rows ->
                let cost = toInteger (length rows)
                 in (fromInteger cost / fromIntegral n ^ known, cost)

cells :: Constraint -> [Int]
cells (Table ids _) = ids
cells (Permute ids) = ids

-- Explain counts successful partial assignments, independently of engine scheduling.
-- Only this diagnostic enumerates the intermediate results.
counts :: Query -> [Int]
counts (Query n _ goals) = map length (drop 1 (scanl extend [Map.empty] goals))
  where
    extend states goal = states >>= matches goal
    matches (Table ids rows) state = do
        row <- rows
        foldM bind state (zip ids row)
    matches (Permute ids) state = do
        let free = filter (`Map.notMember` state) ids
            used = Set.fromList [x | i <- ids, Just x <- [Map.lookup i state]]
            available = filter (`Set.notMember` used) [1..n]
        if length free /= length available
            then []
            else [Map.union state (Map.fromList (zip free xs)) | xs <- permutations available]
    bind state (i, x) = case Map.lookup i state of
        Just y | x /= y -> []
        _ -> [Map.insert i x state]
