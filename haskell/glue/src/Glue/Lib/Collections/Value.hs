module Glue.Lib.Collections.Value where

import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.Text (Text)
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..), extractValue, getValueFromIR, hostValue)

type CollectionMap = HM.HashMap (IR Eval) (IR Eval)
type CollectionSet = HS.HashSet (IR Eval)

wrapMap :: CollectionMap -> IR Eval
wrapMap = NativeValue . hostValue

wrapSet :: CollectionSet -> IR Eval
wrapSet = NativeValue . hostValue

withMap :: IR Eval -> (CollectionMap -> Eval (IR Eval)) -> Eval (IR Eval)
withMap c f = maybe (invalid ["map"]) f (getValueFromIR c >>= extractValue)

withSet :: IR Eval -> (CollectionSet -> Eval (IR Eval)) -> Eval (IR Eval)
withSet c f = maybe (invalid ["set"]) f (getValueFromIR c >>= extractValue)

withSetOrVoid :: IR Eval -> (CollectionSet -> Eval (IR Eval)) -> Eval (IR Eval)
withSetOrVoid Void f = f HS.empty
withSetOrVoid value f = withSet value f

shared :: (CollectionMap -> Eval (IR Eval)) -> (CollectionSet -> Eval (IR Eval)) -> IR Eval -> Eval (IR Eval)
shared fm fs c = case getValueFromIR c >>= extractValue of
    Just m -> fm m
    Nothing -> maybe (invalid ["map or set"]) fs (getValueFromIR c >>= extractValue)

invalid :: [Text] -> Eval a
invalid = throwError . wrongArgumentType
