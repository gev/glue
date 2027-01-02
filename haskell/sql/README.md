# SQL

`Glue.Lib.SQL` builds typed SQLite queries and table definitions. The bundled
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

## Types that depend on a row

Run [channels.glue](channels.glue) with `cabal run sql -- --channels`.
Device 1 has two channels and device 2 has one. The same index 2 passes
for the first device and fails for the second.

```lisp
(def (between? low high x) (and (>= x low) (<= x high)))
(type (Range low high) (intersection Integer (between? low high)))
(type (ChannelIndex count) (Range 1 count))

(query
    (devices :id ?device :channels ?count)
    (channels :device_id ?device :index ?index)
    (valid? (ChannelIndex ?count) ?index)
    (select ?device ?index)
    (order-by ?device ?index))
```

SQLite checks the bounds for each joined row. The lower bound is a bound
parameter. The upper bound refers to the device column. A type argument can
also be an expression such as `(+ ?count 1)`. Use
`(not (valid? (ChannelIndex ?count) ?index))` to find violations, or
`(select (:ok (valid? (ChannelIndex ?count) ?index)))` to return a boolean.
The demo checks indices 0, 1, 2 and 3 for device 1 and indices 1 and 2 for
device 2. It reports (1, 0), (1, 3) and (2, 2) as violations.

`valid?` handles scalar types, enumerations, records, `union`, `intersection`,
`difference` and `complement`. Pass a source alias to check all of its fields.
A NULL fails the check for Integer and passes the check for `(union Integer Void)`.

Glue functions such as `(between? 1 ?count ?index)` can also appear directly
in a query. The compiler expands a single expression in the function's lexical
environment. The body can call other such functions and use the SQL operators
above. Native predicates without a translatable body and list membership
are unsupported.

## Creating a table from a type

The same rule can be fixed when declaring a table. Save this example as
`create.glue` and run `cabal run sql -- --write house.db create.glue`.

```lisp
(do
    (def (between? low high x) (and (>= x low) (<= x high)))
    (type (Range low high) (intersection Integer (between? low high)))
    (type (ChannelIndex count) (Range 1 count))
    (type (Channel count) (:device_id Integer :index (ChannelIndex count)))

    (def channels (table 'channels (Channel 12)))
    (def ddl (create-table channels))
    (run db ddl))
```

`table` describes the columns. `create-table` builds a statement, and
`(sql ddl)` shows it without running it. Only `(run db ddl)` creates the
table and returns `void`. The CLI needs `--write` for this operation. It
creates the database file if missing. An existing table causes an error.

SQLite enforces storage classes, required fields and translated refinements
through `NOT NULL` and `CHECK`. Here it rejects indices below 1 or above 12,
including writes from other applications. SQLite requires literal constants
inside CHECK, so `(params ddl)` is empty. SELECT values stay parameterized.
Use a query for bounds from another table. The library does not migrate
existing tables or implement INSERT, UPDATE or DELETE.
