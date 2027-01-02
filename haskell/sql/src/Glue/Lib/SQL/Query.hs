module Glue.Lib.SQL.Query (
    query, queryImpl, groupKey, checkGroup, limitClause,
) where

import Control.Monad (unless, when)
import Data.List (partition)
import Data.Set qualified as Set
import Data.Text (Text)
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..), hostValue)
import Glue.Lib.SQL.Expression
import Glue.Lib.SQL.Fragment
import Glue.Lib.SQL.From
import Glue.Lib.SQL.OrderBy (orderBy)
import Glue.Lib.SQL.Select
import Glue.Lib.SQL.Value
import Glue.Lib.SQL.Variable
import Glue.Lib.Types.Value (Expr)

query :: Expr
query = Special queryImpl

queryImpl :: [Expr] -> Eval Expr
queryImpl forms = do
    let (tables, rest) = partition isSource forms
    sources <- from tables
    parts <- compileClauses sources rest
    checkGrouping parts
    let statement = renderQuery parts
        output = [(name, term.field) | (name, term) <- parts.fields]
        value = hostValue Query{..}
    pure (NativeValue value)

data Clauses = Clauses
    { fields :: Projection
    , relation :: Fragment
    , restrictions :: [Fragment]
    , groups :: [Fragment]
    , having :: [Term]
    , orders :: [Term]
    , limit :: Fragment
    }

compileClauses :: From -> [Expr] -> Eval Clauses
compileClauses From{..} forms = do
    let (options, tests) = partition isOption forms
        single = singleClause options
        relation = source

    fields <- single "select" >>= select scope
    conditions <- whereConditions options tests
    predicates <- traverse (condition scope) conditions
    let restrictions = filters <> predicates
    groups <- single "group-by" >>= traverse (groupKey scope)
    having <- single "having" >>= traverse (predicate scope)
    orders <- single "order-by" >>= traverse (orderBy scope fields)
    limit <- single "limit" >>= limitClause
    pure Clauses{..}

isSource :: Expr -> Bool
isSource form@(List (Symbol op : args))
    | op `elem` sourceKeywords = True
    | [Object{}] <- args = not (isOption form)
isSource _ = False

isOption :: Expr -> Bool
isOption (List (Symbol op : _)) =
    op `elem` ["select", "where", "group-by", "having", "order-by", "limit"]
isOption _ = False

arguments :: [Expr] -> Text -> [[Expr]]
arguments options key = [args | List (Symbol op : args) <- options, key == op]

singleClause :: [Expr] -> Text -> Eval [Expr]
singleClause options key = case arguments options key of
    [] -> pure []
    [args@(_ : _)] -> pure args
    _ -> failure ("Empty or duplicate " <> key)

whereConditions :: [Expr] -> [Expr] -> Eval [Expr]
whereConditions options tests = do
    let clauses = arguments options "where"
    when (any null clauses) do
        failure "Empty WHERE"
    pure (tests <> concat clauses)

groupKey :: Scope -> Expr -> Eval Fragment
groupKey scope form = do
    ref <- requireColumn scope form "Expected a column in GROUP BY"
    pure ref.reference

checkGrouping :: Clauses -> Eval ()
checkGrouping Clauses{fields, groups, having, orders}
    | null groups && not (any aggregated projected) =
        unless (null having) do
            failure "HAVING requires grouping or an aggregate"
    | otherwise = mapM_ (checkGroup keys) (projected <> having <> orders)
  where
    projected = map snd fields
    keys = Set.fromList (map sqlText groups)

checkGroup :: Set.Set Text -> Term -> Eval ()
checkGroup keys term = unless (term.columns `Set.isSubsetOf` keys) do
    failure ("Column outside GROUP BY in " <> term.code.sqlText)

limitClause :: [Expr] -> Eval Fragment
limitClause [] = pure mempty
limitClause [Symbol name] | isVariable name = failure "LIMIT cannot refer to a row variable"
limitClause [form] = eval form >>= \case
    value@(Integer n) | n >= 0 -> pure (" LIMIT " <> parameter value)
    _ -> failure "Expected a nonnegative integer LIMIT"
limitClause _ = failure "Expected one LIMIT argument"

renderQuery :: Clauses -> Fragment
renderQuery Clauses{..} =
    "SELECT " <> projection fields
        <> " FROM " <> relation
        <> clause " WHERE " " AND " restrictions
        <> clause " GROUP BY " ", " groups
        <> clause " HAVING " " AND " (map code having)
        <> clause " ORDER BY " ", " (map code orders)
        <> limit
  where
    clause _ _ [] = mempty
    clause prefix sep xs = prefix <> separate sep xs
