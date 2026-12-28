module Logic.Glue.Lib.Relational.Permute (permute) where

import Glue.Eval (apply)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (binaryGoal)
import Logic.Glue.Lib.Relational.Types (GlueIR, bad)
import Logic.Relational.Goal (GoalExpr (..))

-- Accept Prolog's literal (red blue) as well as an evaluated Glue list.
-- A constructor makes the first atom visible to Glue's term scoping.
permute :: GlueIR
permute = Special $ \case
    [xs, ys] -> apply binding [listTerm xs, listTerm ys]
    args -> bad ["two list terms for permute"] (List args)
  where
    binding = binaryGoal "permute" PermuteExpr
    listTerm expr@(List (Symbol op : rest))
        | elem op ["quote", "#", "list"] = expr
        | any isBar rest = expr
        | otherwise = List (Symbol "#" : Symbol op : rest)
    listTerm expr = expr
    isBar (Symbol "|") = True
    isBar _ = False
