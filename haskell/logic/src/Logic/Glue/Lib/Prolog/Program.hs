module Logic.Glue.Lib.Prolog.Program (program) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectClause, wrap)
import Logic.Prolog.Program qualified as Program

-- | Assemble clauses in source order.
program :: GlueIR
program = Special $ \expressions -> do
    clauses <- mapM (\expr -> eval expr >>= expectClause "program clause") expressions
    pure $ wrap $ LogicProgramValue (Program.program clauses)
