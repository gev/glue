module Glue.Lib.List.Concat where

import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

concat :: IR Eval
concat = NativeFunc concatImpl

concatImpl :: IR Eval -> Eval (IR Eval)
concatImpl ir1 = pure $ NativeFunc (concatTo ir1)

concatTo :: IR Eval -> IR Eval -> Eval (IR Eval)
concatTo ir1 ir2 = case (ir1, ir2) of
    (Void, value) -> pure value
    (value, Void) -> pure value
    (String xs, String ys) -> pure $ String (xs <> ys)
    (List xs, List ys) -> pure $ List (xs <> ys)
    _ -> throwError $ wrongArgumentType ["two lists or two strings"]
