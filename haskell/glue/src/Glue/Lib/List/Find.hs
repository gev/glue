module Glue.Lib.List.Find where

import Glue.Lib.List.Sequence (asList)
import Glue.Eval (Eval, apply, throwError)
import Glue.Eval.Exception
import Glue.IR (IR (..))

find :: IR Eval
find = NativeFunc findImpl

findImpl :: IR Eval -> Eval (IR Eval)
findImpl predicateIR = pure $ NativeFunc (findIn predicateIR)

findIn :: IR Eval -> IR Eval -> Eval (IR Eval)
findIn predicate list = case asList list of
    Void -> pure Void
    List xs -> do
        -- Find first element that satisfies predicate
        findElement predicate xs
    _ -> throwError $ wrongArgumentType ["function", "list"]

-- Helper function to find first element satisfying predicate
findElement :: IR Eval -> [IR Eval] -> Eval (IR Eval)
findElement _ [] = pure Void
findElement predicate (x : xs) = do
    -- Evaluate (predicate x) and check if it returns true
    result <- apply predicate [x]
    case result of
        Bool True -> pure x
        Bool False -> findElement predicate xs
        _ -> throwError $ wrongArgumentType ["boolean result from predicate"]
