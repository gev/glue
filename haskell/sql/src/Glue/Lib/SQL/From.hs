module Glue.Lib.SQL.From (
    From (..), from, add, sourceKeywords, introduce, matchField,
) where

import Control.Monad (foldM, unless, when)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..), extractValue)
import Glue.Lib.SQL.Expression (Term (..), binary, columnTerm, condition, expression)
import Glue.Lib.SQL.Fragment
import Glue.Lib.SQL.Value
import Glue.Lib.SQL.Variable
import Glue.Lib.Types.Value (Expr)

data From = From
    { scope :: Scope
    , source :: Fragment
    , filters :: [Fragment]
    }

sourceKeywords :: [Text]
sourceKeywords = ["from", "join", "left-join", "cross-join"]

from :: [Expr] -> Eval From
from [] = failure "Missing query source"
from forms = foldM add (From emptyScope mempty []) forms

add :: From -> Expr -> Eval From
add current = \case
    List [Symbol "from", table@(Symbol name)] -> do
        let scope = current.scope{implicit = Just name}
        start current{scope} name table
    List [Symbol "from", Symbol alias, table] ->
        start current alias table
    List [Symbol "join", Symbol alias, table, on] ->
        joinSource InnerJoin current alias table on
    List [Symbol "left-join", Symbol alias, table, on] ->
        joinSource LeftJoin current alias table on
    List [Symbol "cross-join", Symbol alias, table] ->
        crossJoin current alias table
    List [Symbol name, Object fields] | name `notElem` sourceKeywords ->
        patternSource current name fields
    _ -> failure "Invalid source or join"

start :: From -> Text -> Expr -> Eval From
start current alias table = do
    unless (Map.null current.scope.sources) do
        failure "Duplicate FROM"
    (scope, source) <- introduce current.scope alias table False
    pure (From scope source [])

data Join = InnerJoin | LeftJoin

joinSource :: Join -> From -> Text -> Expr -> Expr -> Eval From
joinSource join current alias table on = do
    when (Map.null current.scope.sources) do
        failure "JOIN requires a previous source"
    let (keyword, nullable) = case join of
            InnerJoin -> (" JOIN ", False)
            LeftJoin -> (" LEFT JOIN ", True)
    (scope, sql) <- introduce current.scope alias table nullable
    test <- condition scope on
    let source = current.source <> keyword <> sql <> " ON " <> test
    pure current{scope, source}

crossJoin :: From -> Text -> Expr -> Eval From
crossJoin current alias table = do
    when (Map.null current.scope.sources) do
        failure "CROSS JOIN requires a previous source"
    (scope, sql) <- introduce current.scope alias table False
    let source = current.source <> " CROSS JOIN " <> sql
    pure current{scope, source}

-- The first pattern contributes WHERE filters. Later patterns attach their
-- constraints to the join, including equalities for shared variables.
patternSource :: From -> Text -> Map Text Expr -> Eval From
patternSource current name fields = do
    let index = Map.size current.scope.sources + 1
        alias = "t" <> Text.pack (show index)
    (initial, sql) <- introduce current.scope alias (Symbol name) False
    (scope, clauses) <- foldM (matchField alias) (initial, []) (Map.toList fields)
    if index == 1
        then pure (From scope sql clauses)
        else do
            let source = current.source <> patternJoin sql clauses
            pure current{scope, source}

patternJoin :: Fragment -> [Fragment] -> Fragment
patternJoin sql [] = " CROSS JOIN " <> sql
patternJoin sql clauses = " JOIN " <> sql <> " ON " <> separate " AND " clauses

introduce :: Scope -> Text -> Expr -> Bool -> Eval (Scope, Fragment)
introduce scope alias form nullable = do
    checkAlias scope alias
    (sql, fields) <- eval form >>= relation
    let columns = if nullable then Map.map nullableField fields else fields
        sources = Map.insert alias columns scope.sources
    pure (scope{sources}, sql <> " AS " <> identifier alias)

checkAlias :: Scope -> Text -> Eval ()
checkAlias scope alias = do
    checkName alias
    let aliases = map Text.toCaseFold (Map.keys scope.sources)
    when (isVariable alias || Text.toCaseFold alias `elem` aliases) do
        failure ("Invalid or duplicate source alias " <> alias)

relation :: Expr -> Eval (Fragment, Fields)
relation (NativeValue value)
    | Just (Table name fields) <- extractValue value =
        pure (identifier name, fields)
    | Just Query{..} <- extractValue value =
        pure (parens statement, Map.fromList output)
relation _ = failure "Expected a table or query"

matchField :: Text -> (Scope, [Fragment]) -> (Text, Expr) -> Eval (Scope, [Fragment])
matchField alias (scope, clauses) (key, pat) = do
    ref <- column scope alias key
    (next, clause) <- matchColumn scope ref pat
    pure (next, clauses <> maybeToList clause)

matchColumn :: Scope -> Column -> Expr -> Eval (Scope, Maybe Fragment)
matchColumn scope ref = \case
    Symbol "_" -> pure (scope, Nothing)
    Symbol name | isVariable name -> bind scope name ref
    form -> do
        value <- expression scope form
        when value.aggregated do
            failure "Aggregate in table pattern"
        comparison <- binary "=" (columnTerm ref) value
        pure (scope, Just comparison.code)
