{- | Prolog-style anonymous variables for Glue.

Each lookup of @_@ must create a different logical variable. Glue's
Evaluable constructor runs an action on symbol lookup, so the script can
write @_@ directly in a term without calling a constructor or supplying a
counter. A globally unique source name prevents separate evaluations from
accidentally sharing a binding before the solver freshens clauses.
-}
module Logic.Glue.Lib.Prolog.Wildcard (wildcard) where

import Data.Unique (hashUnique, newUnique)
import Glue.Eval (liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), wrap)
import Logic.Prolog.Term qualified as Term

wildcard :: GlueIR
wildcard = Evaluable $ do
    unique <- liftIO newUnique
    pure $ wrap $ LogicTermValue $ Term.var ("_anonymous_" <> show (hashUnique unique))
