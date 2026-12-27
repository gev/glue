module Logic.Glue.Lib.Prolog.Var (var) where

import Data.Text qualified as T

import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, wrap)
import Logic.Prolog.Term qualified as Term

-- | Construct a named logic variable from a Glue string or quoted symbol.
var :: GlueIR
var = NativeFunc $ \case
    String name -> pure $ wrap $ LogicTermValue (Term.var $ T.unpack name)
    Symbol name -> pure $ wrap $ LogicTermValue (Term.var $ T.unpack name)
    got -> bad ["variable name as String or Symbol"] got
