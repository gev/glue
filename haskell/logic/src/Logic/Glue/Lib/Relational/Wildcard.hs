module Logic.Glue.Lib.Relational.Wildcard (wildcard) where

import Data.Unique (hashUnique, newUnique)
import Glue.Eval (liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), wrap)
import Logic.Relational.Term (TermRef (..))

wildcard :: GlueIR
wildcard = Evaluable $ do
    unique <- liftIO newUnique
    pure $ wrap $ TermValue (VariableRef (hashUnique unique) "_")
