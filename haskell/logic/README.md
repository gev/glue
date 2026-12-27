# Logic

This package compares three search engines using Glue programs that define
the relations themselves:

- einstein-prolog.glue builds a reusable Horn-clause program and asks two
  Prolog-style queries.
- einstein-kanren.glue defines the finite-domain relations in Glue. The same
  source is run once with the package's small Kanren kernel and once with the
  external typedKanren package.

The Haskell bindings provide only generic logic values and operations:
variables, atoms, equality, disequality, conjunction, disjunction, and solving.
The Kanren examples define the puzzle's domains,
all-different constraints, left-of relation, adjacency relation, clues, and
queries in Glue. The Haskell code does not contain an Einstein solution.

Both Kanren backends receive the same relational program, so their results can
be compared without differences in how the puzzle was encoded.

The first Kanren query projects the solved values as five house rows, ordered
from left to right. Each row has the fields color, nationality, drink,
cigarette, and pet. Glue relations such as color_at and house_at perform the
conversion from the category-to-position solution into those rows. The
second query returns exactly the two requested nationalities: the water
drinker and the zebra owner.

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
as ordinary Glue relations.
