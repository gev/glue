module Logic.Glue.Lib.Prolog.Atom (atom) where


import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, wrap)
import Logic.Prolog.Term qualified as Term

-- | Construct a constant term from a quoted Glue symbol or string.
atom :: GlueIR
atom = NativeFunc $ \case
    Symbol name -> pure $ wrap $ LogicTermValue (Term.atom name)
    String name -> pure $ wrap $ LogicTermValue (Term.atom name)
    got -> bad ["atom name as quoted Symbol or String"] got
