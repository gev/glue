module Glue.Lib.SQL.Variable (
    Column (..), Scope (..), emptyScope, isVariable, column, resolve, requireColumn, bind,
) where

import Control.Monad (unless)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment (Fragment, identifier, parens)
import Glue.Lib.SQL.Value
import Glue.Lib.Types.Value (Expr)

data Column = Column
    { reference :: Fragment
    , field :: Field
    }

-- Variables belong to one query and never mutate the Glue environment.
data Scope = Scope
    { sources :: Map Text Fields
    , variables :: Map Text Column
    , implicit :: Maybe Text
    }

emptyScope :: Scope
emptyScope = Scope Map.empty Map.empty Nothing

isVariable :: Text -> Bool
isVariable = Text.isPrefixOf "?"

column :: Scope -> Text -> Text -> Eval Column
column scope alias key = do
    fields <- case Map.lookup alias scope.sources of
        Just fields -> pure fields
        Nothing -> failure ("Unknown source " <> alias)
    field <- case Map.lookup key fields of
        Just field -> pure field
        Nothing -> failure ("Unknown column " <> alias <> "." <> key)
    let reference = identifier alias <> "." <> identifier key
    pure Column{..}

-- A bare name can also be a Glue parameter. Only unqualified names that
-- don't refer to a column may fall back to evaluation in Glue.
resolve :: Scope -> Expr -> Eval (Maybe Column)
resolve scope = \case
    Symbol name | isVariable name -> variable scope name
    Symbol name -> implicitColumn scope name
    DottedSymbol _ [alias, key] -> Just <$> column scope alias key
    DottedSymbol{} -> failure "Expected alias.column"
    _ -> pure Nothing

variable :: Scope -> Text -> Eval (Maybe Column)
variable scope name = case Map.lookup name scope.variables of
    Just ref -> pure (Just ref)
    Nothing -> failure ("Unbound SQL variable " <> name)

implicitColumn :: Scope -> Text -> Eval (Maybe Column)
implicitColumn scope name
    | Just alias <- scope.implicit
    , Just fields <- Map.lookup alias scope.sources
    , Map.member name fields = Just <$> column scope alias name
    | otherwise = pure Nothing

requireColumn :: Scope -> Expr -> Text -> Eval Column
requireColumn scope form message = resolve scope form >>= \case
    Just ref -> pure ref
    Nothing -> failure message

bind :: Scope -> Text -> Column -> Eval (Scope, Maybe Fragment)
bind _ "?" _ = failure "Expected a name after ?"
bind scope name col = case Map.lookup name scope.variables of
    Nothing -> do
        let variables = Map.insert name col scope.variables
        pure (scope{variables}, Nothing)
    Just previous -> do
        unless (compatible previous.field.kind col.field.kind) do
            failure ("Incompatible column types for " <> name)
        let equality = parens (previous.reference <> " = " <> col.reference)
        pure (scope, Just equality)
