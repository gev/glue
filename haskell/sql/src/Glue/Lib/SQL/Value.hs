module Glue.Lib.SQL.Value (
    Kind (..), Field (..), Fields, Table (..), Query (..), CreateTable (..),
    failure, checkName, expectQuery, statementOf, rowSchema,
    scalar, baseField, numeric, compatible, fieldOf, nullableField,
) where

import Control.Monad (foldM, when)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Eval (Eval)
import Glue.Lib.SQL.Error (failure)
import Glue.IR (IR (..), extractValue)
import Glue.Lib.SQL.Fragment (Fragment)
import Glue.Lib.Types.Value (Expr, Scalar (..), Schema (..), scalarOf)

data Kind = Exact Scalar | Number
    deriving stock (Eq, Show)

data Field = Field
    { kind :: Kind
    , schema :: Schema
    , nullable :: Bool
    }

type Fields = Map Text Field

data Table = Table Text Fields

data Query = Query
    { statement :: Fragment
    , output :: [(Text, Field)]
    }

newtype CreateTable = CreateTable Fragment

statementOf :: Expr -> Eval Fragment
statementOf (NativeValue value) | Just (CreateTable sql) <- extractValue value = pure sql
statementOf value = statement <$> expectQuery value

checkName :: Text -> Eval ()
checkName name = when (Text.null name || Text.any (== '\0') name) do
    failure "Expected a nonempty identifier without NUL"

expectQuery :: Expr -> Eval Query
expectQuery (NativeValue v) | Just q <- extractValue v = pure q
expectQuery _ = failure "Expected a query"

rowSchema :: [(Text, Field)] -> Schema
rowSchema fields = Record (Map.map schema (Map.fromList fields))

scalar :: Scalar -> Field
scalar s = Field (Exact s) (Scalar s) False

baseField :: Kind -> Field
baseField (Exact kind) = scalar kind
baseField Number = Field Number (Union (Scalar SInteger) (Scalar SFloat)) False

numeric :: Kind -> Bool
numeric k = k == Exact SInteger || k == Exact SFloat || k == Number

compatible :: Kind -> Kind -> Bool
compatible a b = a == b || (numeric a && numeric b)

-- Retain refinements for value checks, but never probe user predicates
-- with made-up samples to guess a storage type.
fieldOf :: Text -> Schema -> Eval Field
fieldOf name (Union (Choices [Void]) inner) = nullableField <$> fieldOf name inner
fieldOf name (Union inner (Choices [Void])) = nullableField <$> fieldOf name inner
fieldOf name schema = case representation schema of
    Just k -> pure (Field k schema False)
    Nothing -> failure ("Unsupported SQL type for column " <> name)

representation :: Schema -> Maybe Kind
representation = \case
    Scalar kind -> Just (Exact kind)
    Choices (first : rest) -> do
        initial <- Exact <$> scalarOf first
        foldM addChoice initial rest
    Union a b -> do
        left <- representation a
        right <- representation b
        commonKind left right
    Intersection a b -> intersectKinds (representation a) (representation b)
    Difference base _ -> representation base
    _ -> Nothing
  where
    addChoice kind value = do
        next <- scalarOf value
        commonKind kind (Exact next)

commonKind :: Kind -> Kind -> Maybe Kind
commonKind left right
    | left == right = Just left
    | numeric left && numeric right = Just Number
    | otherwise = Nothing

-- A predicate refines a value without specifying a storage kind.
-- Intersecting Number with a particular numeric kind narrows it.
intersectKinds :: Maybe Kind -> Maybe Kind -> Maybe Kind
intersectKinds Nothing right = right
intersectKinds left Nothing = left
intersectKinds (Just Number) (Just kind) | numeric kind = Just kind
intersectKinds (Just kind) (Just Number) | numeric kind = Just kind
intersectKinds left right
    | left == right = left
    | otherwise = Nothing

nullableField :: Field -> Field
nullableField f
    | f.nullable = f
    | otherwise = f{schema = Union (Choices [Void]) f.schema, nullable = True}
