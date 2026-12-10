module Glue.Lib.List.Position where

import Glue.Lib.List.Sequence (asList)
import Glue.Eval (Eval, apply, throwError)
import Glue.Eval.Exception
import Glue.IR (IR (..))

position :: IR Eval
position = NativeFunc positionImpl

positionImpl :: IR Eval -> Eval (IR Eval)
positionImpl predicateIR = pure $ NativeFunc (positionIn predicateIR)

positionIn :: IR Eval -> IR Eval -> Eval (IR Eval)
positionIn predicate list = case asList list of
    Void -> pure Void
    List xs ->
        -- Find index of first element that satisfies predicate
        findPosition predicate xs 0
    _ -> throwError $ wrongArgumentType ["function", "list"]

-- Helper function to find position of first element satisfying predicate
findPosition :: IR Eval -> [IR Eval] -> Int -> Eval (IR Eval)
findPosition _ [] _ = throwError $ wrongArgumentType ["element satisfying predicate"]
findPosition predicate (x : xs) idx = do
    -- Evaluate (predicate x) and check if it returns true
    result <- apply predicate [x]
    case result of
        Bool True -> pure $ Integer (fromIntegral idx)
        Bool False -> findPosition predicate xs (idx + 1)
        _ -> throwError $ wrongArgumentType ["boolean result from predicate"]
