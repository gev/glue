# Logic

This package compares three search engines using Glue programs that define
the relations themselves:

- einstein-prolog.glue builds a reusable Horn-clause program and asks two
  Prolog-style queries.
- einstein-kanren.glue defines the finite-domain relations in Glue. The same
  source is run once with the package's small Kanren kernel and once with the
  external typedKanren package.

## Kanren syntax in Glue

A relation is an ordinary Glue function that returns a goal. Combine goals
with `all` (conjunction) and `any` (alternatives). Bind a goal with `def` to
reuse it in several queries. Both engines evaluate the same Glue source.

```lisp
(do
    (def (left_of ?a ?b)
        (any (all (equal ?a first) (equal ?b second))
             (all (equal ?a second) (equal ?b third))))

    (def (next_to ?a ?b)
        (any (left_of ?a ?b) (left_of ?b ?a)))

    (def clue (equal ?middle second))
    (solve (?where)
        clue
        (next_to first ?middle)
        (next_to ?middle ?where)
        (different ?where first)))
```

This returns `((:where third))`. The two calls to `next_to` share `?middle`.
Within `all`, `any`, `equal`, `different`, and projection-first queries, an
unbound `?name` creates a logic variable and an unbound term such as `first`
creates an atom. Existing Glue bindings and function parameters take precedence.

Named variables belong to the current Glue scope. Functions capture variables
introduced before their definition. Each call creates its own local variables.
A query gives new names a local scope, and each `_` is independent.

The projection-first form joins the goals with `all`. A flat projection
produces an object per answer. A nested projection such as
`((?middle ?where) (?where))` preserves its list shape. The original
`(solve goal (# x y))` form and explicit `var` and `atom` constructors still work.

In the Einstein puzzle, `?red` is a position and `red` is a color. The
`positions` function constrains each category to five different houses using
`any`, `equal`, and `different`. The first query returns five houses ordered
from left to right. The second uses the same solution goal to find the water
drinker and zebra owner directly.

## Prolog syntax in Glue

The Prolog bindings read terms directly in rule heads, relation calls, `equal`,
`member`, and `permute`. A symbol beginning with `?` denotes a named variable, and
`_` denotes a fresh anonymous variable. Other symbols denote atoms.
A parenthesized term is a logical list, such as `(a b)` or `()`.
A final `| ?tail` supplies the remaining list, as in `(?head | ?tail)`.
Use `(struct name args...)` for a compound term. The decoder translates
lists to `Sequence [Term symbol] (Maybe (Term symbol))`. Use `closed [x,y]` for a complete list or `open [x,y] rest` for an open list. The goals `Member item values` and `Permute input output` take two terms each.

```lisp
(rule light-on-channel
    ((?light ?channel)
        (bind ?light ?channel)
        (equal ?channel CH4)))
```

The Prolog goal `(permute (red blue) ?colors)` enumerates permutations
in Haskell. Either argument may supply the finite, complete list. If neither
list has a known end, the goal currently produces no answers. Repeated
elements can produce duplicate answers.

Named variables are shared by name within a clause or query. The solver
freshens clause variables on each invocation. `solve` projects named variables directly, as in
`(solve db (?x) (color ?x))`. These forms read their arguments as syntax and
do not resolve them in the Glue environment. The public Prolog forms are
`rule`, `program`, `equal`, `member`, `permute`, and `solve`.
Use `(rule name ((arguments...) goals...) ...)`. Each clause has its own
variables. Clauses are alternatives in declaration order. Goals in one clause
must all succeed. A clause with only an argument list is a fact.
A new definition replaces the local binding like `def`. Previously assembled
programs retain their original definitions. Calls match by name and arity.

```lisp
(rule left_of
    ((?a ?b (?a ?b | _)))
    ((?a ?b (_ | ?tail))
        (left_of ?a ?b ?tail)))
(def db (program left_of))
```

Pass relation names and goals directly in order. Write `?name`, `_`, atoms,
lists, and structures directly in term positions.

## Running

From the Glue repository root:

    cabal run logic

The executable runs the Prolog Glue program and then runs the shared Kanren
Glue program with each of its two backends. The library itself
does not depend on Glue's parser or on a Prolog syntax parser; Glue is only the
host language used by these integration examples.

## Current scope

The small Kanren kernel supports first-order terms, unification, disequality,
goal conjunction, disjunction, and a depth-first search stream. The
typedKanren bridge uses a single generic, statically typed atom carrier.
No Einstein-specific value types are defined in Haskell.
Neither Kanren implementation currently includes a general finite-domain
constraint propagator; the example expresses its finite domain and constraints
with ordinary Glue relations.
