module Types.Glue.Lib.Types.Type (declare) where

import Control.Monad (unless)
import Data.Set qualified as Set
import Glue.Eval (Eval, defineVarEval, eval)
import Glue.IR (IR (..))
import Types.Glue.Lib.Types.Construct (construct)
import Types.Glue.Lib.Types.Schema

declare :: [Expr] -> Eval Expr
declare (Symbol name : args@(_ : _)) = do
    schema <- case args of
        [Object fields] -> Record name <$> traverse resolve fields
        _ -> do
            names <- traverse literal args
            unless (Set.size (Set.fromList names) == length names) $
                failure (name <> " contains duplicate alternatives")
            pure (Choices name names)
    defineVarEval name (Special (construct schema))
    pure Void
  where
    resolve (Symbol s) | s `elem` ["Integer", "Number", "Float", "String", "Bool", "Symbol"] =
        pure (Primitive s)
    resolve field = eval field >>= schemaOf
    literal (Symbol s) = pure s
    literal _ = failure "Expected an enumeration of symbols or a field object"
declare _ = failure "Expected a type name and a nonempty definition"
