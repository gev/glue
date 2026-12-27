module Logic.Glue.Lib.Prolog.Rule (rule) where

import Glue.Eval (defineVarEval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Term (decodeGoal, decodePredicate)
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, wrap)
import Logic.Prolog.Clause qualified as Clause

-- | Decode every alternative before replacing the local binding.
-- The solver freshens each clause independently on every invocation.
rule :: GlueIR
rule = Special $ \case
    Symbol name : alternatives@(_ : _) -> do
        clauses <- mapM (decodeClause name) alternatives
        defineVarEval name (wrap (LogicRelationValue clauses))
        pure Void
    args -> bad ["relation name and one or more clauses"] (List args)
  where
    decodeClause name (List (List args : goals)) = do
        headPredicate <- decodePredicate (Symbol name : args)
        Clause.rule headPredicate <$> mapM decodeGoal goals
    decodeClause _ expr = bad ["clause with an argument list followed by goals"] expr
