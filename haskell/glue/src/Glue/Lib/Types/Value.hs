module Glue.Lib.Types.Value where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval, apply, throwError)
import Glue.Eval.Exception (runtimeException)
import Glue.IR (IR (..), extractValue, hostValue)

type Expr = IR Eval

data Schema
    = Choices [Expr]
    | ListOf Schema
    | Record (Map Text Schema)
    | Predicate (Expr -> Eval Bool)
    | Union Schema Schema
    | Intersection Schema Schema
    | Difference Schema Schema

wrap :: Schema -> Expr
wrap = NativeValue . hostValue

failure :: Text -> Eval a
failure = throwError . runtimeException "type-error" . String

schemaOf :: Expr -> Eval Schema
schemaOf (NativeValue value) | Just schema <- extractValue value = pure schema
schemaOf f@NativeFunc{} = pure (Predicate (testPredicate f))
schemaOf f@Closure{} = pure (Predicate (testPredicate f))
schemaOf _ = failure "Expected a type or predicate"

-- apply evaluates its arguments. Keep symbols and lists as data.
testPredicate :: Expr -> Expr -> Eval Bool
testPredicate f x = do
    result <- apply f [List [Special (const (pure x)), Void]]
    case result of
        Bool b -> pure b
        _ -> failure "Expected a boolean result from predicate"

accepts :: Schema -> Expr -> Eval Bool
accepts (Choices xs) x = pure (x `elem` xs)
accepts (ListOf element) (List xs) = andM (map (accepts element) xs)
accepts ListOf{} _ = pure False
accepts (Record fields) (Object props)
    | Map.keysSet fields == Map.keysSet props =
        andM (Map.elems (Map.intersectionWith accepts fields props))
accepts Record{} _ = pure False
accepts (Predicate check) x = check x
accepts (Union a b) x = do
    ok <- accepts a x
    if ok then pure True else accepts b x
accepts (Intersection a b) x = andM [accepts a x, accepts b x]
accepts (Difference a b) x = andM [accepts a x, not <$> accepts b x]

andM :: [Eval Bool] -> Eval Bool
andM [] = pure True
andM (check : rest) = do
    ok <- check
    if ok then andM rest else pure False

binary :: (Schema -> Schema -> Schema) -> Expr -> Eval Expr
binary op left = do
    a <- schemaOf left
    pure $ NativeFunc $ \right -> wrap . op a <$> schemaOf right
