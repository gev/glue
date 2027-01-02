module Glue.Lib.SQL.Select (Projection, select, projection) where

import Control.Monad (when)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Expression (Term (..), columnTerm, expression)
import Glue.Lib.SQL.Fragment (Fragment, identifier, separate)
import Glue.Lib.SQL.Value (checkName, failure)
import Glue.Lib.SQL.Variable
import Glue.Lib.Types.Value (Expr)

type Projection = [(Text, Term)]

select :: Scope -> [Expr] -> Eval Projection
select scope items = do
    fields <- selectFields scope items
    checkNames (map fst fields)
    pure fields

selectFields :: Scope -> [Expr] -> Eval Projection
selectFields scope = \case
    [Object props] -> traverse (namedField scope) (Map.toList props)
    [Symbol alias]
        | Just fields <- Map.lookup alias scope.sources ->
            traverse (sourceField scope alias) (Map.keys fields)
    items -> traverse (inferredField scope) items

namedField :: Scope -> (Text, Expr) -> Eval (Text, Term)
namedField scope (name, form) = do
    checkName name
    term <- expression scope form
    pure (name, term)

sourceField :: Scope -> Text -> Text -> Eval (Text, Term)
sourceField scope alias name = do
    ref <- column scope alias name
    pure (name, columnTerm ref)

inferredField :: Scope -> Expr -> Eval (Text, Term)
inferredField scope = \case
    DottedSymbol _ [alias, name] -> sourceField scope alias name
    form@(Symbol name) -> do
        ref <- requireColumn scope form ("Unknown column " <> name)
        let key = Text.dropWhile (== '?') name
        pure (key, columnTerm ref)
    _ -> failure "Give computed columns a name in SELECT"

checkNames :: [Text] -> Eval ()
checkNames [] = failure "Expected a nonempty SELECT"
checkNames names = do
    let unique = Set.fromList (map Text.toCaseFold names)
    when (Set.size unique /= length names) do
        failure "Duplicate output column"

projection :: Projection -> Fragment
projection fields = separate ", " (map renderField fields)
  where
    renderField (name, term) = term.code <> " AS " <> identifier name
