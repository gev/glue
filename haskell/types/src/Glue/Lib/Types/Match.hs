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
choose (List [patternExpr, body] : rest) subject =
    matchPattern patternExpr subject >>= \case
        Nothing -> choose rest subject
        Just bindings -> evalBranch bindings body
choose _ _ = failure "Expected a pattern and a branch expression"

type Bindings = [(Text, Expr)]

evalBranch :: Bindings -> Expr -> Eval Expr
evalBranch bindings body = do
    outer <- getEnv
    putEnv (pushFrame outer)
    mapM_ (uncurry defineVarEval) bindings
    result <- eval body
    putEnv outer
    pure result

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
    pure if ok then Just [] else Nothing

bindFields :: Map.Map Text Expr -> [(Text, Expr)] -> Bindings -> Eval (Maybe Bindings)
bindFields _ [] bindings = pure (Just bindings)
bindFields props ((key, pat) : rest) bindings
    | Just value <- Map.lookup key props =
        matchField bindings value pat >>= \case
            Nothing -> pure Nothing
            Just updated -> bindFields props rest updated
    | otherwise = pure Nothing

matchField :: Bindings -> Expr -> Expr -> Eval (Maybe Bindings)
matchField bindings value = \case
    Symbol "_" -> pure (Just bindings)
    Symbol name | Text.isPrefixOf "?" name ->
        case lookup name bindings of
            Nothing -> pure (Just ((name, value) : bindings))
            Just previous -> check previous
    pat -> eval pat >>= check
  where
    check :: Expr -> Eval (Maybe Bindings)
    check expected = pure if expected == value then Just bindings else Nothing
