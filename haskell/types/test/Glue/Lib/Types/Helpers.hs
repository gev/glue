module Glue.Lib.Types.Helpers where

import Data.Either (isLeft)
import Glue.Eval (Eval, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value
import Test.Hspec

returns :: (Eq a, Show a) => Eval a -> a -> Expectation
returns action expected = runEvalSimple action [mempty] >>= \case
    Left err -> expectationFailure (show err)
    Right (actual, _) -> actual `shouldBe` expected

fails :: Eval Expr -> Expectation
fails action = runEvalSimple action [mempty] >>= \result -> result `shouldSatisfy` isLeft

one :: Expr
one = wrap (Choices [Integer 1])

unexpectedPredicate :: Expr
unexpectedPredicate = NativeFunc \_ -> failure "unexpected call"

invoke :: Eval Expr -> Expr -> Eval Expr
invoke action x = action >>= \case
    NativeFunc f -> f x
    _ -> failure "Expected a unary function"
