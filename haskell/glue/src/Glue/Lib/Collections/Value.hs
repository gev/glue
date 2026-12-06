module Glue.Lib.Collections.Value where

import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.Text (Text)
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..), extractValue, hostValue)

type CollectionMap = HM.HashMap (IR Eval) (IR Eval)
type CollectionSet = HS.HashSet (IR Eval)

wrapMap :: CollectionMap -> IR Eval
wrapMap = NativeValue . hostValue

wrapSet :: CollectionSet -> IR Eval
wrapSet = NativeValue . hostValue

extractMap :: IR Eval -> Maybe CollectionMap
extractMap (NativeValue value) = extractValue value
extractMap _ = Nothing

extractSet :: IR Eval -> Maybe CollectionSet
extractSet (NativeValue value) = extractValue value
extractSet _ = Nothing

withMap :: IR Eval -> (CollectionMap -> Eval (IR Eval)) -> Eval (IR Eval)
withMap c f = maybe (invalid ["map"]) f (extractMap c)

withSet :: IR Eval -> (CollectionSet -> Eval (IR Eval)) -> Eval (IR Eval)
withSet c f = maybe (invalid ["set"]) f (extractSet c)

shared :: (CollectionMap -> Eval (IR Eval)) -> (CollectionSet -> Eval (IR Eval)) -> IR Eval -> Eval (IR Eval)
shared fm fs c = case extractMap c of
    Just m -> fm m
    Nothing -> maybe (invalid ["map or set"]) fs (extractSet c)

invalid :: [Text] -> Eval a
invalid = throwError . wrongArgumentType
