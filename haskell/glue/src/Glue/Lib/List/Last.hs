module Glue.Lib.List.Last where

import Glue.Lib.List.Sequence (asList)
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

last :: IR Eval
last = NativeFunc lastImpl

lastImpl :: IR Eval -> Eval (IR Eval)
lastImpl arg = case asList arg of
    Void -> pure Void
    List [] -> pure Void
    List xs -> pure $ Prelude.last xs
    _ -> throwError $ wrongArgumentType ["list"]
