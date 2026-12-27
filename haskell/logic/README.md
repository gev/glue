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

This returns `(:where third)`. The two calls to `next_to` share `?middle`.
Within `all`, `any`, `equal`, `different`, and projection-first queries, an
unbound `?name` creates a logic variable and an unbound term such as `first`
creates an atom. Existing Glue bindings and function parameters take precedence.

Named variables belong to the current Glue scope. Functions capture variables
introduced before their definition. Each call creates its own local variables.
A query gives new names a local scope, and each `_` is independent.

### Choosing the answer shape

All three engines follow the same convention. A query with no answers returns
`()`. A single answer comes back directly. Two or more answers form a list
with one item per solution.

```lisp
(solve (?color) (equal ?color red) (equal ?color blue))
; ()

(solve (?color) (equal ?color blue))
; (:color blue)

(solve (?color) (any (equal ?color red) (equal ?color blue)))
; ((:color red) (:color blue))

(solve (?houses)
    (equal ?houses ((?color ?house) (?house ?color)))
    (equal ?color blue)
    (equal ?house second))
; (:houses ((blue second) (second blue)))
```

Each projected variable becomes a field in the answer object. The first
argument `(?houses)` selects the field. The goal `equal` binds that variable
to a list of rows. Variables inside those rows can be bound by later goals.
A row beginning with a logic variable can be written as `(?color ?house)`.
Use `(# yellow norwegian)` for a list starting with an atom.

The goal-first form also works. For example,
`(do (def x (var 'x)) (solve (equal x (atom 'blue)) (# x)))` returns
`(:x blue)`. Use `(atom 'blue)` when the name `blue` already has a Glue binding.

### Following a clue through the Einstein example

In [einstein-kanren.glue](einstein-kanren.glue), `?red` is the position of
the red house and `red` is its color. The clue `(equal ?brit ?red)` puts the
Brit and the red house at the same position. Each call to `positions` gives
five attributes five different house positions.

Define `solution` before the lookup functions so that they capture its
position variables. The first query declares `?houses` in `solve`. Each
`house_at` call supplies the values for one row of `?houses`.
The second asks for two nationalities directly.

```lisp
(solve (?water_drinker ?zebra_owner)
    solution
    (owner_at ?water ?water_drinker)
    (owner_at ?zebra ?zebra_owner))
```

The answer is `(:water_drinker norwegian :zebra_owner german)`.
Here `?water` denotes a position shared with `solution`. The query returns
the nationality at that position under the key `:water_drinker`.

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
