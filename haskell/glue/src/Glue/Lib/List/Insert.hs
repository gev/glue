module Glue.Lib.List.Insert (insert) where

import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..))

insert :: IR Eval
insert = NativeFunc $ \index -> pure $ NativeFunc $ \value -> pure $ NativeFunc $ insertAt index value

insertAt :: IR Eval -> IR Eval -> IR Eval -> Eval (IR Eval)
insertAt (Integer n) _ Void | n == 0 = pure Void
insertAt (Integer n) Void (String text) | n >= 0 && n <= T.length text = pure $ String text
insertAt (Integer n) value (List items)
    | n >= 0 && n <= length items =
        let (before, after) = splitAt n items
         in pure $ List (before <> [value] <> after)
insertAt (Integer n) (String piece) (String text)
    | n >= 0 && n <= T.length text =
        let (before, after) = T.splitAt n text
         in pure $ String (before <> piece <> after)
insertAt _ _ _ = throwError $ wrongArgumentType ["valid insertion index, value and sequence"]
