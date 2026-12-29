module Glue.Lib.Types.Match where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Env (pushFrame)
import Glue.Eval (Eval, defineVarEval, eval, getEnv, putEnv)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value

match :: Expr
match = Special matchImpl

matchImpl :: [Expr] -> Eval Expr
matchImpl (subject : branches@(_ : _)) = eval subject >>= choose branches
matchImpl _ = failure "Expected a value and match branches"

choose :: [Expr] -> Expr -> Eval Expr
choose [] _ = failure "No matching branch"
choose (List [patternExpr, body] : rest) x = do
    bindings <- matchPattern patternExpr x
    case bindings of
        Nothing -> choose rest x
        Just vars -> do
            env <- getEnv
            putEnv (pushFrame env)
            mapM_ (uncurry defineVarEval) vars
            result <- eval body
            putEnv env
            pure result
choose _ _ = failure "Expected a pattern and a branch expression"

type Bindings = [(Text, Expr)]

matchPattern :: Expr -> Expr -> Eval (Maybe Bindings)
matchPattern (Symbol "_") _ = pure (Just [])
matchPattern (List [t, Object fields]) x = do
    schema <- eval t >>= schemaOf
    ok <- accepts schema x
    case x of
        Object props | ok -> bindFields props (Map.toList fields) []
        _ -> pure Nothing
matchPattern t x = do
    schema <- eval t >>= schemaOf
    ok <- accepts schema x
    pure $ if ok then Just [] else Nothing

bindFields :: Map.Map Text Expr -> [(Text, Expr)] -> Bindings -> Eval (Maybe Bindings)
bindFields _ [] vars = pure (Just vars)
bindFields props ((key, pat) : rest) vars = case Map.lookup key props of
    Nothing -> pure Nothing
    Just value -> case pat of
        Symbol "_" -> next vars
        Symbol name | Text.isPrefixOf "?" name -> case lookup name vars of
            Nothing -> next ((name, value) : vars)
            Just previous -> check previous
        _ -> eval pat >>= check
      where
        next = bindFields props rest
        check expected = if expected == value then next vars else pure Nothing
