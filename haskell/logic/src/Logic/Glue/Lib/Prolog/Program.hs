module Logic.Glue.Lib.Prolog.Program (program) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectClause, wrap)
import Logic.Prolog.Program qualified as Program

-- | Assemble clauses supplied directly or as a Glue list.
program :: GlueIR
program = Special $ \expressions -> do
    values <- mapM eval expressions
    clauses <- case values of
        [List items] -> mapM (expectClause "program clauses") items
        items -> mapM (expectClause "program clauses") items
    pure $ wrap $ LogicProgramValue (Program.program clauses)
