module Types.Glue.Lib.Solve (solve) where

import Glue.IR (IR (Special))
import Types.Glue.Lib.Search (Mode (Manual), prepare, runSearch)
import Types.Glue.Lib.Types.Schema (Expr)
import Types.Search.Query (Engine)

solve :: Engine -> Expr
solve engine = Special $ \args -> do
    (query, _) <- prepare Manual args
    runSearch engine query
