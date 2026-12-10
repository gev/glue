module Glue.Lib.List.Range where

import Glue.Eval (Eval, eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

range :: IR Eval
range = Special rangeImpl

rangeImpl :: [IR Eval] -> Eval (IR Eval)
rangeImpl rawArgs = do
    args <- mapM eval rawArgs
    case args of
        [Integer n] -> makeRange 0 n (if n < 0 then -1 else 1)
        [Integer start, Integer stop] -> makeRange start stop (if start > stop then -1 else 1)
        [Integer start, Integer stop, Integer step] -> makeRange start stop step
        _ -> throwError $ wrongArgumentType ["integer stop, or start and stop with optional step"]

makeRange :: Int -> Int -> Int -> Eval (IR Eval)
makeRange _ _ 0 = throwError $ wrongArgumentType ["nonzero step"]
makeRange start stop step =
    let inRange = if step > 0 then (< toInteger stop) else (> toInteger stop)
        values = iterate (+ toInteger step) (toInteger start)
     in pure $ List $ map (Integer . fromInteger) $ takeWhile inRange values
