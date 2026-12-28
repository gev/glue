{- | Glue-facing helpers shared by the logic binding libraries.

This module contains only Glue infrastructure common to multiple backends;
backend-specific payloads and decoders live beside their binding libraries.
-}
module Logic.Glue.Types (GlueIR, symbolArgument, bad, evalAnswer) where

import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval, eval, getEnv, throwError)
import Glue.Env qualified as Env
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

type GlueIR = IR Eval

symbolArgument :: Text -> GlueIR -> Eval Text
symbolArgument _ (Symbol value) = pure value
symbolArgument _ (String value) = pure value
symbolArgument label got = bad [label <> " as a Glue symbol or string"] got

bad :: [Text] -> GlueIR -> Eval a
bad expected got =
    throwError $ wrongArgumentType (expected <> ["received: " <> T.pack (show got)])

-- Evaluate named answer atoms in Glue while leaving unbound logic atoms and
-- residual variables as data. Lists are answer values, never function calls.
evalAnswer :: GlueIR -> Eval GlueIR
evalAnswer value = case value of
    Object fields -> Object <$> traverse evalAnswer fields
    List items -> List <$> mapM evalAnswer items
    Symbol name | not (T.isPrefixOf "?" name) -> do
        env <- getEnv
        case Env.lookupVar name env of
            Right _ -> eval value
            Left _ -> pure value
    _ -> pure value
