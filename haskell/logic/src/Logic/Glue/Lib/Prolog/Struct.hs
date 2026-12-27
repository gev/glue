module Logic.Glue.Lib.Prolog.Struct (struct) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectTerm, symbolArgument, wrap)
import Logic.Prolog.Term qualified as Term

{- | Fix a function symbol, then accept any number of term arguments.

The first application is a curried native function. It returns a Special so
the resulting constructor can receive the entire argument list at once.
That lets Glue define one @house@ for every arity used by the puzzle.
-}
struct :: GlueIR
struct = NativeFunc $ \functor -> do
    name <- symbolArgument "structure functor" functor
    pure $ Special $ \rawArguments -> do
        terms <- mapM (\argument -> eval argument >>= expectTerm "structure argument") rawArguments
        pure $ wrap $ LogicTermValue (Term.struct name terms)
