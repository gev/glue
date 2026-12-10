module Glue.Lib.Data.At (at, lookupAt) where

import Data.HashMap.Strict qualified as HM
import Data.List ((!?))
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..), Value (..), extractValue)
import Glue.Lib.Collections.Value (CollectionMap, CollectionSet)

-- | Access a field, sequence position or native map key.
at :: IR Eval
at = NativeFunc $ pure . NativeFunc . lookupAt

lookupAt :: IR Eval -> IR Eval -> Eval (IR Eval)
lookupAt target accessor =
    case (target, accessor) of
        (NativeValue value, key) | Just m <- extractValue @CollectionMap value -> pure $ HM.lookupDefault Void key m
        (NativeValue value, _) | Just _ <- extractValue @CollectionSet value -> throwError $ wrongArgumentType ["indexable target"]
        (Void, _) -> pure Void
        (_, Void) -> pure Void
        (String text, Integer index) ->
            pure
                if index >= 0 && index < T.length text
                    then String . T.singleton $ T.index text index
                    else Void
        (List list, Integer index) ->
            pure . fromMaybe Void $ list !? index
        (Object object, String field) ->
            pure . fromMaybe Void $ M.lookup field object
        (Object object, Symbol field) ->
            pure . fromMaybe Void $ M.lookup field object
        (Object object, DottedSymbol _ field) -> nestedLookup field object
        (NativeValue (Value _ getters), String field) ->
            fromMaybe (pure Void) $ M.lookup field getters
        (NativeValue (Value _ getters), Symbol field) ->
            fromMaybe (pure Void) $ M.lookup field getters
        (NativeValue (Value _ getters), DottedSymbol _ fields) -> nestedNativeLookup fields getters
        _ -> throwError $ wrongArgumentType ["target", "accessor"]
  where
    nestedLookup [] _ = pure Void
    nestedLookup [key] obj =
        pure . fromMaybe Void $ M.lookup key obj
    nestedLookup (key : rest) obj =
        case M.lookup key obj of
            Just (Object subObj) -> nestedLookup rest subObj
            _ -> pure Void

    nestedNativeLookup [] _ = pure Void
    nestedNativeLookup [key] getters =
        fromMaybe (pure Void) $ M.lookup key getters
    nestedNativeLookup (key : rest) getters =
        case M.lookup key getters of
            Just evalAction -> do
                resolvedIR <- evalAction
                case resolvedIR of
                    Object subObj -> nestedLookup rest subObj
                    NativeValue (Value _ subGetters) -> nestedNativeLookup rest subGetters
                    _ -> pure Void
            _ -> pure Void
