module Types.Glue.Lib.Explain (explain) where

import Data.Map.Strict qualified as Map
import Glue.IR (IR (..))
import Types.Glue.Lib.Search (Mode (..), prepare)
import Types.Glue.Lib.Types.Schema (Expr, failure)
import Types.Search.Plan (counts)

explain :: Expr
explain = Special $ \case
    [List (Symbol op : args)] | op == "solve" || op == "solve-planned" -> do
        (query, steps) <- prepare (if op == "solve-planned" then Planned else Manual) args
        pure (List (zipWith entry (map fst steps) (counts query)))
    _ -> failure "Expected (explain (solve ...)) or (explain (solve-planned ...))"
  where
    entry goal n = Object (Map.fromList [("goal", goal), ("remaining", Integer n)])
