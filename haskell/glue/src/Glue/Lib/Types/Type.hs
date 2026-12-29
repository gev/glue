module Glue.Lib.Types.Type where

import Control.Monad (unless)
import Data.List (nub)
import Glue.Eval (Eval, defineVarEval, eval)
import Glue.IR (IR (..))
import Glue.Lib.Builtin.Lambda (extractSymbols, makeClosure)
import Glue.Lib.Types.Value

declare :: Expr
declare = Special declareImpl

declareImpl :: [Expr] -> Eval Expr
declareImpl (Symbol name : args@(_ : _)) = do
    value <- build args
    defineVarEval name value
    pure Void
declareImpl (List (Symbol name : params@(_ : _)) : args@(_ : _)) = do
    names <- either (const (failure "Expected parameter names")) pure (extractSymbols params)
    unless (nub names == names) $ failure "Duplicate type parameter"
    -- Build in the closure's lexical environment after binding the parameters.
    family <- makeClosure names [List [NativeFunc (const (build args)), Void]]
    defineVarEval name family
    pure Void
declareImpl _ = failure "Expected a type name and a nonempty definition"

build :: [Expr] -> Eval Expr
build args = do
    values <- traverse eval args
    case values of
        [Object fields] -> wrap . Record <$> traverse schemaOf fields
        [x] | not (literal x) -> wrap <$> schemaOf x
        xs -> do
            unless (all literal xs) $ failure "Expected literal alternatives"
            unless (nub xs == xs) $ failure "Duplicate alternative"
            pure (wrap (Choices xs))
  where
    literal Symbol{} = True
    literal Integer{} = True
    literal Float{} = True
    literal String{} = True
    literal Bool{} = True
    literal _ = False
