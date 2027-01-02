module Glue.Lib.SQL.Expression (
    Term (..),
    columnTerm,
    literal,
    expression,
    combine,
    binary,
    numericField,
    requireNumber,
    predicate,
    condition,
    validTerm,
) where

import Control.Monad (unless, when)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment
import Glue.Lib.SQL.Function
import Glue.Lib.SQL.Term
import Glue.Lib.SQL.Valid qualified as Valid
import Glue.Lib.SQL.Value
import Glue.Lib.SQL.Variable
import Glue.Lib.Types.Value (Expr, Scalar (..), Schema, accepts, scalarOf, schemaOf)

literal :: Expr -> Eval Term
literal value = case scalarOf value of
    Just kind -> pure (Term (parameter value) (scalar kind) Set.empty False)
    Nothing -> failure "Expected a scalar SQL parameter"

expression :: Scope -> Expr -> Eval Term
expression scope = \case
    List (Symbol op : args) -> application scope op args
    List{} -> failure "Expected a SQL expression"
    form | Map.null scope.sources -> eval form >>= capturedValue
    form -> resolve scope form >>= \case
        Just ref -> pure (columnTerm ref)
        Nothing -> eval form >>= literal

capturedValue :: Expr -> Eval Term
capturedValue value = case termOf value of
    Just term -> pure term
    Nothing -> literal value

application :: Scope -> Text -> [Expr] -> Eval Term
application scope op args = case (op, args) of
    ("quote", [value]) -> literal value
    ("valid?", [target, subject]) -> membership scope target subject
    ("count", []) -> pure (Term "COUNT(*)" (scalar SInteger) Set.empty True)
    ("count", [arg]) -> aggregate scope "COUNT" arg
    ("sum", [arg]) -> aggregate scope "SUM" arg
    ("avg", [arg]) -> aggregate scope "AVG" arg
    ("min", [arg]) -> aggregate scope "MIN" arg
    ("max", [arg]) -> aggregate scope "MAX" arg
    ("null?", [arg]) -> nullTest scope arg
    ("not", [arg]) -> negation scope arg
    ("and", _ : _ : _) -> logical scope " AND " args
    ("or", _ : _ : _) -> logical scope " OR " args
    (_, [x, y]) | Just token <- lookup op operators -> do
        left <- expression scope x
        right <- expression scope y
        binary token left right
    _ -> do
        closure <- lookupFunction op
        arguments <- traverse (argument scope (expression scope)) args
        expand (expression emptyScope) closure arguments

membership :: Scope -> Expr -> Expr -> Eval Term
membership scope target subject = do
    form <- withReferences scope (expression scope) target
    schema <- eval form >>= schemaOf
    value <- argument scope (expression scope) subject
    Valid.valid (predicate emptyScope) schema value

validTerm :: Schema -> Term -> Eval Term
validTerm schema term = Valid.valid (predicate emptyScope) schema (symbolic term)

operators :: [(Text, Fragment)]
operators =
    [ ("eq", "="), ("==", "="), ("ne", "<>"), ("!=", "<>")
    , ("<", "<"), ("<=", "<="), (">", ">"), (">=", ">=")
    , ("+", "+"), ("-", "-"), ("*", "*")
    ]

aggregate :: Scope -> Fragment -> Expr -> Eval Term
aggregate scope function arg = do
    term <- expression scope arg
    when term.aggregated do
        failure "Nested aggregate"
    result <- aggregateField function term
    let sql = function <> parens term.code
    pure (Term sql result Set.empty True)

-- Only COUNT is guaranteed to return a value for an empty input.
aggregateField :: Fragment -> Term -> Eval Field
aggregateField function term = case function of
    "COUNT" -> pure (scalar SInteger)
    "AVG" -> do
        requireNumber term
        pure (nullableField (scalar SFloat))
    "SUM" -> do
        requireNumber term
        let result = numericField term.field.kind
        pure (nullableField result)
    _ -> pure (nullableField term.field)

nullTest :: Scope -> Expr -> Eval Term
nullTest scope arg = do
    term <- expression scope arg
    let sql = parens (term.code <> " IS NULL")
    pure term{code = sql, field = scalar SBool}

negation :: Scope -> Expr -> Eval Term
negation scope arg = do
    term <- predicate scope arg
    let sql = parens ("NOT " <> term.code)
    pure (combine sql (scalar SBool) [term])

logical :: Scope -> Fragment -> [Expr] -> Eval Term
logical scope separator args = do
    terms <- traverse (predicate scope) args
    let sql = parens (separate separator (map code terms))
    pure (combine sql (scalar SBool) terms)

binary :: Fragment -> Term -> Term -> Eval Term
binary op left right = do
    result <- if op `elem` ["+", "-", "*"]
        then arithmeticField left right
        else comparisonField op left right
    let sql = parens (left.code <> " " <> op <> " " <> right.code)
    pure (combine sql result [left, right])

arithmeticField :: Term -> Term -> Eval Field
arithmeticField left right = do
    requireNumber left
    requireNumber right
    let kinds = [left.field.kind, right.field.kind]
    pure if
        | Exact SFloat `elem` kinds -> scalar SFloat
        | Number `elem` kinds -> numericField Number
        | otherwise -> scalar SInteger

comparisonField :: Fragment -> Term -> Term -> Eval Field
comparisonField op left right = do
    unless (compatible left.field.kind right.field.kind) do
        failure "Incompatible comparison types"
    when (op == "=" || op == "<>") do
        validateLiteral left right
        validateLiteral right left
    pure (scalar SBool)

validateLiteral :: Term -> Term -> Eval ()
validateLiteral term value = case value.code of
    Fragment "?" [x] | not (Set.null term.columns) -> do
        valid <- accepts term.field.schema x
        unless valid do
            failure ("Invalid value for " <> term.code.sqlText)
    _ -> pure ()

numericField :: Kind -> Field
numericField = baseField

requireNumber :: Term -> Eval ()
requireNumber term =
    unless (numeric term.field.kind) do
        failure "Expected a numeric expression"

predicate :: Scope -> Expr -> Eval Term
predicate scope form = do
    term <- expression scope form
    unless (term.field.kind == Exact SBool) do
        failure "Expected a boolean condition"
    pure term

condition :: Scope -> Expr -> Eval Fragment
condition scope form = do
    term <- predicate scope form
    when term.aggregated do
        failure "Aggregate in JOIN or WHERE"
    pure term.code
