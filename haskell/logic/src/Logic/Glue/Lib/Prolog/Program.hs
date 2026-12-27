module Logic.Glue.Lib.Prolog.Program (program) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectRelation, wrap)
import Logic.Prolog.Program qualified as Program

-- | Snapshot the selected relations, preserving clause order.
program :: GlueIR
program = Special $ \expressions -> do
    relations <- mapM (\expr -> eval expr >>= expectRelation "program relation") expressions
    pure $ wrap $ LogicProgramValue (Program.program (concat relations))
