module Logic.Glue.Lib.Relational.Atom (atom) where

import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), wrap)
import Logic.Relational.Term (TermRef (..))
import Logic.Glue.Types (symbolArgument)

-- | Construct a domain-neutral logical constant from a Glue symbol or string.
atom :: GlueIR
atom = NativeFunc $ \rawValue -> do
    value <- symbolArgument "logical atom" rawValue
    pure $ wrap $ TermValue (ValueRef value)
