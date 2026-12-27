{- | Build a logic list from Glue terms.

Both @(symbols red green)@ and @(symbols (# red green))@ represent the same
list. The first is a variadic special-form call; the second supplies one
already constructed Glue list. Neither form changes the logic kernel.
-}
module Logic.Glue.Lib.Prolog.Symbols (symbols) where

import Glue.Eval (eval)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), expectTerm, wrap)
import Logic.Prolog.Term qualified as Term

symbols :: GlueIR
symbols = Special $ \rawArguments -> do
    arguments <- mapM eval rawArguments
    terms <- case arguments of
        [List values] -> mapM (expectTerm "symbols element") values
        values -> mapM (expectTerm "symbols element") values
    pure $ wrap $ LogicTermValue $ foldr cons nil terms
  where
    nil = Term.atom "nil"
    cons headValue tailValue = Term.struct "cons" [headValue, tailValue]
