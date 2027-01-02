module Glue.Lib.Types.Type where

import Control.Monad (unless)
import Data.List (nub)
import Data.Maybe (isJust)
import Glue.Eval (Eval, defineVarEval, eval)
import Glue.IR (IR (..))
import Glue.Lib.Builtin.Lambda (extractSymbols, makeClosure)
import Glue.Lib.Types.Describe (withDescription)
import Glue.Lib.Types.Value

declare :: Expr
declare = Special declareImpl

declareImpl :: [Expr] -> Eval Expr
declareImpl (Symbol name : args@(_ : _)) = do
    value <- build args
    defineVarEval name value
    pure Void
declareImpl (List (Symbol name : params@(_ : _)) : args@(_ : _)) = do
    names <- case extractSymbols params of
        Left _ -> failure "Expected parameter names"
        Right names -> pure names
    unless (nub names == names) do
        failure "Duplicate type parameter"
    -- Build in the closure's lexical environment after binding the parameters.
    let instantiate = NativeFunc \_ -> build args
    family <- makeClosure names [List [instantiate, Void]]
    defineVarEval name family
    pure Void
declareImpl _ = failure "Expected a type name and a nonempty definition"

build :: [Expr] -> Eval Expr
build args = traverse eval args >>= \case
    [Object fields] -> do
        schema <- Record <$> traverse schemaOf fields
        pure case args of
            [declaration@Object{}] -> withDescription schema declaration
            _ -> wrap schema
    [value@NativeValue{}] -> do
        -- Preserve the declaration metadata of a type alias.
        _ <- schemaOf value
        pure value
    [value] | not (isLiteral value) -> wrap <$> schemaOf value
    alternatives -> buildChoices alternatives

buildChoices :: [Expr] -> Eval Expr
buildChoices alternatives = do
    unless (all isLiteral alternatives) do
        failure "Expected literal alternatives"
    unless (nub alternatives == alternatives) do
        failure "Duplicate alternative"
    pure (wrap (Choices alternatives))

isLiteral :: Expr -> Bool
isLiteral = isJust . scalarOf
