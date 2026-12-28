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
    (def street '(first second third))

    (rule left_of
        ((?left ?right (?left ?right | _)))
        ((?left ?right (_ | ?tail))
            (left_of ?left ?right ?tail)))

    (rule next_to
        ((?a ?b ?xs) (left_of ?a ?b ?xs))
        ((?a ?b ?xs) (left_of ?b ?a ?xs)))

    (solve (?where)
        (next_to second ?where street)
        (different ?where first)))
```

This returns `(:where third)`. The first clause of `left_of` matches the first two
positions. The second skips one position and tries the tail. On this street,
`second` has two neighbors. `different` excludes `first`.

### Grouped clauses

Write `(rule name ((arguments...) goals...) ...)` and call the relation
directly in `solve`. Each clause is an alternative (`any`). The argument
patterns must match and every goal in the clause must hold (`all`). A clause
with only its argument list is a fact.

Each clause has independent `?variables`. Repeated names within a clause
refer to the same term and every `_` is independent. A bare name in a rule
pattern denotes an atom. The pattern `(?left ?right | _)` matches two
consecutive elements at the front of a list, ignoring the rest.

Calls to named relations in a rule body are delayed automatically. You can
define mutually recursive relations before running a query. Put the
shortening step before recursion to terminate on finite lists. Ordinary
`def` functions still compose goals with `all` and `any` and can call rules.
Both backends use the same search and unification primitives as before.

### Lists and recursive goals

- `permute` relates two lists with the same elements in any order.
  `(solve (?c) (permute (red green blue) (blue ?c red)))` returns
  `(:c green)`. Either side can supply the complete list. You can pass
  a Glue list such as `street`, a literal list, or a list introduced by a
  preceding `equal`. If neither side has a known end, the goal gives no
  answers. Repeated elements can give duplicate answers. Both Kanren engines
  and Prolog use Haskell's `Data.List.permutations`.
- `all_different` takes its arguments directly. For example,
  `(all_different ?a ?b ?c)` imposes `different` on each of the three
  pairs. Later bindings must satisfy every pair. Zero or one argument
  succeeds automatically. With two arguments it behaves like `different`.
  To compare two lists as whole terms, pass both lists as arguments.
- `(member ?x street)` is a shared Haskell goal in both Kanren bindings.
  It produces one answer per matching occurrence. For a known list the
  engines try each element directly. For a logic variable, constrain its list
  to a finite length before enumerating all answers.
- `(equal (?head | ?tail) xs)` splits a nonempty list. On `'(a b c)`,
  `?head` is `a` and `?tail` is `(b c)`. The same goal builds the list
  when the head and tail are known. `(left right | ?rest)` matches two
  consecutive values at the start of the list.
- `delay` suspends a named relation call until search reaches it. Each
  invocation receives its own local variables. Put the list match before
  the recursive call so an empty street ends the search.

The Einstein example defines the street order once. Membership, immediate
left and adjacency work on any finite street. The five-way distinctness
constraint and the five requested rows still reflect this puzzle's size.

Within goals and projection-first queries, an unbound `?name` creates a logic variable and an unbound term such as `first`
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
Brit and the red house at the same position. Each category uses the same street:

```lisp
(permute street (?red ?green ?white ?yellow ?blue))
```

The color variables receive the five street positions exactly once each.
There are 120 possible orders before the clues narrow the search. Use
`all_different` alone when you only need distinct values and do not need to
use every position.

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
