module Types.Glue.Lib.SolvePlanned (solvePlanned) where

import Glue.IR (IR (Special))
import Types.Glue.Lib.Search (Mode (Planned), prepare, runSearch)
import Types.Glue.Lib.Types.Schema (Expr)
import Types.Search.Query (Engine)

solvePlanned :: Engine -> Expr
solvePlanned engine = Special $ \args -> do
    (query, _) <- prepare Planned args
    runSearch engine query
