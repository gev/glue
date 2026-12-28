module Types.Glue.Lib.Types.Construct (construct, evaluateAs) where

import Data.Map.Strict qualified as Map
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..), extractValue, hostValue)
import Types.Glue.Lib.Types.Schema

construct :: Schema -> [Expr] -> Eval Expr
construct schema [NativeValue token] | Just Inspect <- extractValue @Inspect token =
    pure (NativeValue (hostValue schema))
construct schema [expr] = do
    value <- evaluateAs schema expr
    either failure (const (pure value)) (check (nameOf schema) schema value)
construct schema _ = failure (nameOf schema <> " expects one value")

-- Bare alternatives are literals only when the expected type declares them.
evaluateAs :: Schema -> Expr -> Eval Expr
evaluateAs (Choices _ options) expr@(Symbol s) | s `elem` options = pure expr
evaluateAs (Record name fields) (Object props) =
    Object <$> Map.traverseWithKey field props
  where
    field key raw = case Map.lookup key fields of
        Just schema -> evaluateAs schema raw
        Nothing -> failure (name <> "." <> key <> " is unknown")
evaluateAs _ expr = eval expr
