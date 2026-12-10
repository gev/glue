module Glue.Lib.List.Butlast where

import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

butlast :: IR Eval
butlast = NativeFunc butlastImpl

butlastImpl :: IR Eval -> Eval (IR Eval)
butlastImpl arg = case arg of
    String text -> pure $ String (T.dropEnd 1 text)
    Void -> pure Void
    List [] -> pure $ List []
    List [_] -> pure $ List []
    List xs -> pure $ List (init xs)
    _ -> throwError $ wrongArgumentType ["list"]
