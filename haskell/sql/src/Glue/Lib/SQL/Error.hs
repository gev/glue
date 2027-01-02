module Glue.Lib.SQL.Error (failure) where

import Data.Text (Text)
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (runtimeException)
import Glue.IR (IR (String))

failure :: Text -> Eval a
failure = throwError . runtimeException "sql-error" . String
