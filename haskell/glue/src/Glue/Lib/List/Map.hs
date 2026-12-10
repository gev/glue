module Glue.Lib.List.Map where

import Glue.Lib.List.Sequence (asList)
import Glue.Eval (Eval, apply, throwError)
import Glue.Eval.Exception
import Glue.IR (IR (..))

map :: IR Eval
map = NativeFunc mapImpl

mapImpl :: IR Eval -> Eval (IR Eval)
mapImpl funcIR = pure $ NativeFunc (mapOver funcIR)

mapOver :: IR Eval -> IR Eval -> Eval (IR Eval)
mapOver func list = case asList list of
    Void -> pure Void
    List xs -> do
        -- Apply the function to each element by evaluating a list [func, x]
        results <- mapM (\x -> apply func [x]) xs
        pure $ List results
    _ -> throwError $ wrongArgumentType ["function", "list"]
