module Glue.Lib.List.Tail where

import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

tail :: IR Eval
tail = NativeFunc tailImpl

tailImpl :: IR Eval -> Eval (IR Eval)
tailImpl arg = case arg of
    String text -> pure $ String (T.drop 1 text)
    Void -> pure Void
    List (_ : xs) -> pure $ List xs
    List [] -> pure $ List []
    _ -> throwError $ wrongArgumentType ["list"]
