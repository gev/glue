module Glue.Lib.SQL.Valid (valid) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Glue.Eval (Eval)
import Glue.IR (IR (..), isObject)
import Glue.Lib.SQL.Fragment
import Glue.Lib.SQL.Function (expand, symbolic, termOf)
import Glue.Lib.SQL.Term
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr, Scalar (..), Schema (..), accepts, scalarOf)

-- Membership is two-valued even for nullable input. In particular NOT
-- (valid? T x) must find a NULL when T excludes Void.
valid :: (Expr -> Eval Term) -> Schema -> Expr -> Eval Term
valid compile schema subject = case schema of
    Constant result -> pure (constant result)
    Union a b -> both " OR " True a b
    Intersection a b -> both " AND " False a b
    Difference a b -> both " AND NOT " False a b
    Predicate NativeFunc{} -> failure "Cannot translate an opaque native predicate to SQL"
    Predicate closure -> do
        result <- expand compile closure [input subject]
        pure (total result)
    Record fields -> case subject of
        Object props | Map.keysSet fields == Map.keysSet props -> do
            let checks = Map.intersectionWith (valid compile) fields props
            terms <- sequence (Map.elems checks)
            pure (conjunction terms)
        _ -> pure (constant False)
    AnyObject -> pure (constant (isObject subject))
    ListOf{} -> failure "SQL does not support list membership"
    _ -> case termOf subject of
        Just term -> scalarCheck schema term
        Nothing -> constant <$> accepts schema subject
  where
    check part = valid compile part subject
    -- A disjoint storage type can rule out a branch before a predicate
    -- attempts an operation on the wrong kind of column.
    both operator stop a b = do
        left <- check a
        if left.code == (constant stop).code
            then pure left
            else do
                right <- check b
                let sql = parens (left.code <> operator <> right.code)
                pure (combine sql boolean [left, right])

-- A predicate can compare against a value it excludes, e.g. (ne x 0).
-- Check its input using the storage type, without assuming the refinement.
input :: Expr -> Expr
input (Object fields) = Object (Map.map input fields)
input value = case termOf value of
    Nothing -> value
    Just term -> symbolic term{field = inputField term.field}

inputField :: Field -> Field
inputField field
    | field.nullable = nullableField base
    | otherwise = base
  where
    base = baseField field.kind

boolean :: Field
boolean = scalar SBool

constant :: Bool -> Term
constant result = Term (if result then "1" else "0") boolean Set.empty False

total :: Term -> Term
total term = term{code = "COALESCE(" <> term.code <> ", 0)", field = boolean}

conjunction :: [Term] -> Term
conjunction [] = constant True
conjunction terms = combine sql boolean terms
  where
    sql = parens (separate " AND " (map code terms))

scalarCheck :: Schema -> Term -> Eval Term
scalarCheck schema term = do
    sql <- case schema of
        Scalar kind -> pure (storage kind term)
        Choices [Void] -> pure (parens (term.code <> " IS NULL"))
        Choices values -> pure (membership term values)
        _ -> failure "Expected a scalar SQL type"
    pure term{code = sql, field = boolean}

-- SQLite has no distinct storage classes for Bool and Symbol. Check the
-- Glue kind as well as the actual SQLite storage class.
storage :: Scalar -> Term -> Fragment
storage kind term
    | not (matchesKind kind term.field.kind) = "0"
    | otherwise = case kind of
        SInteger -> storedAs "'integer'"
        SFloat | term.field.kind == Exact SFloat ->
            parens (storageClass <> " IN ('real', 'integer')")
        SFloat -> storedAs "'real'"
        SString -> storedAs "'text'"
        SSymbol -> storedAs "'text'"
        SBool -> parens (storedAs "'integer'" <> " AND " <> term.code <> " IN (0, 1)")
  where
    storageClass = "typeof" <> parens term.code
    storedAs name = parens (storageClass <> " = " <> name)

matchesKind :: Scalar -> Kind -> Bool
matchesKind kind (Exact actual) = kind == actual
matchesKind kind Number = kind == SFloat || kind == SInteger

-- Partition mixed numeric choices so 1 and 1.0 remain distinct in Glue.
membership :: Term -> [Expr] -> Fragment
membership term values = case groups of
    [] -> "0"
    _ -> parens (separate " OR " groups)
  where
    kinds = [SInteger, SFloat, SBool, SString, SSymbol]
    groups =
        [ group kind options
        | kind <- kinds
        , matchesKind kind term.field.kind
        , let options = filter (\x -> scalarOf x == Just kind) values
        , not (null options)
        ]
    group kind options =
        let choices = parens (separate ", " (map parameter options))
         in parens (storage kind term <> " AND " <> term.code <> " IN " <> choices)
