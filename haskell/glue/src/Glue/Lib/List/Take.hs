module Glue.Lib.List.Take where

import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

take :: IR Eval
take = NativeFunc takeImpl

takeImpl :: IR Eval -> Eval (IR Eval)
takeImpl countIR = pure $ NativeFunc (takeFrom countIR)

takeFrom :: IR Eval -> IR Eval -> Eval (IR Eval)
takeFrom count list = case (count, list) of
    (Integer n, String text) | n >= 0 -> pure $ String (T.take n text)
    (_, Void) -> pure Void
    (Integer n, List xs) ->
        if n < 0
            then throwError $ wrongArgumentType ["non-negative integer"]
            else pure $ List (Prelude.take (fromIntegral n) xs)
    _ -> throwError $ wrongArgumentType ["number", "list"]
