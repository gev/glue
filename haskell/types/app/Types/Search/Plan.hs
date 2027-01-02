module Types.Search.Plan (plan, counts) where

import Control.Monad (foldM, guard)
import Data.IntMap.Strict qualified as Map
import Data.IntSet qualified as Set
import Data.List (minimumBy, permutations)
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
import Types.Search.Query

-- Select a goal for each prefix without enumerating its solutions.
-- Ties preserve source order. Every successful tuple binds all its cells.
plan :: Int -> [(a, Constraint)] -> [(a, Constraint)]
plan n = go Set.empty
  where
    go _ [] = []
    go bound remaining = step : go next rest
      where
        indexed = zip [0..] remaining
        rank (_, (_, constraint)) = score n bound constraint
        (index, step@(_, goal)) = minimumBy (comparing rank) indexed
        next = Set.union bound (cells goal)
        rest = take index remaining <> drop (index + 1) remaining

-- Estimate compatible rows using uniform, independent bound positions.
-- A permutation has (n-k)! completions when k positions are distinct.
score :: Int -> Set.IntSet -> Constraint -> (Rational, Integer)
score n bound goal = case goal of
    Permute _ -> (fromInteger (factorial (n - known)), factorial n)
    Table _ rows ->
        let cost = toInteger (length rows)
         in (fromInteger cost / fromIntegral n ^ known, cost)
  where
    known = Set.size (Set.intersection bound (cells goal))
    factorial m = product [1 .. toInteger m]

cells :: Constraint -> Set.IntSet
cells = \case
    Table ids _ -> Set.fromList ids
    Permute ids -> Set.fromList ids

type Assignment = Map.IntMap Int

-- Only this diagnostic enumerates intermediate solutions. The initial empty
-- assignment precedes the first goal, so it has no entry in the output.
counts :: Query -> [Int]
counts query = map length (drop 1 prefixes)
  where
    prefixes = scanl extend [Map.empty] query.constraints
    extend states goal = states >>= matches query.size goal

matches :: Int -> Constraint -> Assignment -> [Assignment]
matches _ (Table ids rows) state = do
    row <- rows
    foldM bind state (zip ids row)
  where
    bind current (key, value) = do
        guard (maybe True (== value) (Map.lookup key current))
        pure (Map.insert key value current)
matches n (Permute ids) state = do
    let free = filter (`Map.notMember` state) ids
        used = Set.fromList (mapMaybe (`Map.lookup` state) ids)
        available = filter (`Set.notMember` used) [1..n]
    guard (length free == length available)
    values <- permutations available
    pure (Map.union state (Map.fromList (zip free values)))
