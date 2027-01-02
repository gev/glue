# SQL

`Glue.Lib.SQL` builds typed, parameterized SQLite SELECT queries. The bundled
[lighting.glue](lighting.glue) totals the lighting power in each room. From
the repository root, run the demo and the tests with

```sh
cabal run sql
cabal test sql-test
```

The demo uses an in-memory database and prints

```lisp
((:power 6.0 :room "Hall") (:power 19.5 :room "Kitchen"))
```

For an existing SQLite file, use `cabal run sql -- house.db haskell/sql/lighting.glue`.
The CLI opens the database read-only and binds the connection to `db`.

## Queries with variables

```lisp
(do
    (type User (:id Integer :name String))
    (type Status 'new 'paid)
    (type Order (:user_id Integer :status Status :amount Integer))

    (def users (table 'users User))
    (def orders (table 'orders Order))

    (def (customers minimum)
        (query
            (users :id ?user :name ?name)
            (orders :user_id ?user :status 'paid :amount ?amount)
            (group-by ?user ?name)
            (having (>= (sum ?amount) minimum))
            (select (:customer ?name :total (sum ?amount)))
            (order-by (desc total) ?name)
            (limit 10)))

    (def q (customers 100))
    (run db q))
```

Each pattern introduces a table or a saved query. The first occurrence of
`?user` binds a column. Every subsequent occurrence adds an equality constraint,
including within one pattern. Patterns without a shared variable can produce
a Cartesian product. Use `_` to ignore a field. Names starting with `?` are
local to a query. Ordinary Glue bindings such as `minimum` supply parameters.

`(table 'users User)` describes an existing table. It accepts a symbol or a
string as the table name. Each identifier is quoted as a single name. Values
are passed to SQLite separately from the SQL text.

| Glue expression | Result |
| --- | --- |
| `(sql q)` | SQL text with positional `?` placeholders |
| `(params q)` | Glue values in placeholder order, here `(paid 100 10)` |
| `(schema-of q)` | Type of one result record, usable with `valid?` |
| `(run db q)` | List of checked records, including `()` for no matches |

## Explicit joins

The same query body can use aliases and qualified columns.

```lisp
(query
    (from u users)
    (join o orders (eq u.id o.user_id))
    (where (eq o.status 'paid))
    (group-by u.id u.name)
    (having (>= (sum o.amount) minimum))
    (select (:customer u.name :total (sum o.amount)))
    (order-by (desc total) u.name)
    (limit 10))
```

* `(from users)` allows bare column names. `(from u users)` uses `u.id`.
  Use `(from c (customers 100))` to query an existing result as a subquery.
* `join` and `left-join` take an alias, a source and a condition.
  `cross-join` takes an alias and a source.
* Use either a direct predicate such as `(> ?amount 0)` or `(where (> ?amount 0))`.
  Conditions combine with AND. Supported operators include `eq`, `==`, `ne`,
  `!=`, `<`, `<=`, `>`, `>=`, `and`, `or`, `not`, `null?`, `+`, `-` and `*`.
* Select a whole alias, individual columns or variables, or a record of
  named expressions. Even one selected column produces a record.
  Glue dictionaries use key order. Explicit column lists keep their order.
* Group by columns and use `(count)`, `(count x)`, `sum`, `avg`, `min` or `max`.
  All references outside aggregates must be grouped in aggregate queries.
  Order by source columns, variables or output names with optional `asc` or
  `desc`. LIMIT takes a nonnegative integer.

## Types and execution

Table fields accept Integer, Float, Number, String, Symbol, Bool, scalar
enumerations and refinements such as `(intersection Integer positive?)`.
SQLite stores booleans as 0 or 1 and symbols as text. Use
`(union String Void)` for a nullable string and `(null? u.name)` to test for
SQL NULL. Unmatched right-hand columns of a left join and aggregates over
empty inputs (except count) can also return `void`.

Query construction checks declared columns, scalar compatibility, grouping
and literal equality constraints. `run` checks the projected values against
their full Glue schemas, including custom predicates. Physical table and
column availability is checked by SQLite when preparing the statement.

To embed the library, depend on the Haskell packages `glue`, `types` and `sql`.
Include `Glue.Lib.SQL.sql` alongside the usual
`builtin`, `bool` and `types` modules and bind an open SQLite connection
with `Glue.Lib.SQL.Run.database`. The host owns the connection. See
[app/Main.hs](app/Main.hs) for the full setup.

This version supports SELECT. The expression compiler recognizes the operators
listed above. Wrap a query in a Glue function to parameterize it. Arbitrary
Glue closures inside SQL expressions, schema migration and writes are outside
the current API.
