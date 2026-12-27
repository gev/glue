{- | Glue-facing helpers shared by the logic binding libraries.

This module contains only Glue infrastructure common to multiple backends;
backend-specific payloads and decoders live beside their binding libraries.
-}
module Logic.Glue.Types (GlueIR, symbolArgument, bad) where

import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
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
