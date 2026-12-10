module Glue.Lib.List.Filter where

import Glue.Lib.List.Sequence (characters, joinCharacters)
import Glue.Eval (Eval, apply, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

filter :: IR Eval
filter = NativeFunc filterImpl

filterImpl :: IR Eval -> Eval (IR Eval)
filterImpl predicateIR = pure $ NativeFunc (filterWith predicateIR)

filterWith :: IR Eval -> IR Eval -> Eval (IR Eval)
filterWith predicate list = case list of
    String text -> joinCharacters <$> filterElements predicate (characters text)
    Void -> pure Void
    List xs -> do
        -- Filter elements that satisfy the predicate
        filtered <- filterElements predicate xs
        pure $ List filtered
    _ -> throwError $ wrongArgumentType ["function", "list"]

-- Helper function to filter elements
filterElements :: IR Eval -> [IR Eval] -> Eval [IR Eval]
filterElements _ [] = pure []
filterElements predicate (x : xs) = do
    satisfies <- applyPredicate predicate x
    rest <- filterElements predicate xs
    if satisfies
        then pure (x : rest)
        else pure rest

-- Helper function to apply predicate to an element
applyPredicate :: IR Eval -> IR Eval -> Eval Bool
applyPredicate predicate x = do
    -- Evaluate (pred x) and check if it returns true
    result <- apply predicate [x]
    case result of
        Bool True -> pure True
        Bool False -> pure False
        _ -> throwError $ wrongArgumentType ["boolean result from predicate"]
