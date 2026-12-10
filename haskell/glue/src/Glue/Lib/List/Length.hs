module Glue.Lib.List.Length where

import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

length :: IR Eval
length = NativeFunc lengthImpl

lengthImpl :: IR Eval -> Eval (IR Eval)
lengthImpl arg = case arg of
    String text -> pure $ Integer (T.length text)
    Void -> pure $ Integer 0
    List xs -> pure $ Integer (fromIntegral $ Prelude.length xs)
    _ -> throwError $ wrongArgumentType ["list"]
