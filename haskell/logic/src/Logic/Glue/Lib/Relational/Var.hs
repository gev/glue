module Logic.Glue.Lib.Relational.Var (var) where

import Data.Unique (hashUnique, newUnique)
import Glue.Eval (liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), wrap)
import Logic.Glue.Types (symbolArgument)
import Logic.Relational.Term (TermRef (..))

var :: GlueIR
var = NativeFunc $ \rawName -> do
    name <- symbolArgument "variable name" rawName
    unique <- liftIO newUnique
    pure $ wrap $ TermValue (VariableRef (hashUnique unique) name)
