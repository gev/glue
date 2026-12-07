# Collections module

The native module `ffi.collections` provides immutable runtime maps and sets in Haskell and Dart. Haskell hosts expose `Glue.Lib.Collections.collections`; Dart hosts import `package:glue/lib/collections.dart` and expose `collectionsModule` through the existing module environment or registration machinery.

In Haskell, `empty-set` returns a `NativeValue` wrapping `HashSet (IR Eval)`. `empty-map` returns a `NativeValue` wrapping `HashMap (IR Eval) (IR Eval)`. `extractSet` and `extractMap` in `Glue.Lib.Collections.Value` provide typed access for Haskell integrations. Collection updates use persistent Haskell data structures.

## Collection functions

Arguments below are written in application order. Functions with multiple arguments use the existing native-function currying convention. Collection arguments come first.

### Constructors

| Function | Behavior |
| --- | --- |
| `empty-set` | Evaluate to an empty native set using `Evaluable`. |
| `empty-map` | Evaluate to an empty native map using `Evaluable`. |
| `set-from-list values` | Create a native set from an IR list of elements, removing duplicates according to key equality. An empty list creates an empty set. |
| `map-from-list entries` | Create a native map from an IR list of two-element lists containing a key and value. Later entries replace earlier entries with equal keys. An empty list creates an empty map. |

### Shared functions

| Function | Behavior |
| --- | --- |
| `size collection` | Return the number of entries or elements as an IR integer. |
| `empty? collection` | Return whether the collection is empty. |
| `contains? collection key` | Test map-key presence or set-element membership. |
| `remove collection key` | Return a collection without the key or element. A missing key or element leaves its contents unchanged. |
| `clear collection` | Return an empty collection of the same kind. |

### Map functions

| Function | Behavior |
| --- | --- |
| `get map key` | Return the associated IR value, or `Void` if absent. Use `contains?` to distinguish an absent entry from a stored `Void`. |
| `put map key value` | Return a map with the entry inserted or its existing value replaced. |
| `keys map` | Return an IR list of keys. |
| `values map` | Return an IR list of values. |
| `entries map` | Return an IR list of two-element key/value lists. |
| `merge left right` | Return a map containing both maps' entries; the right map wins on equal keys. |

### Set functions

| Function | Behavior |
| --- | --- |
| `add set value` | Return a set including the value. Adding an equal existing element leaves its contents unchanged. |
| `elements set` | Return an IR list of elements. |
| `union left right` | Return a set containing elements from either set. |
| `intersection left right` | Return a set containing elements present in both sets. |
| `difference left right` | Return a set containing elements in the left set that are absent from the right set. |
| `subset? left right` | Return whether every element of the left set is present in the right set. |

### Operation semantics

- Every operation producing a map or set returns a native value wrapping the corresponding immutable host collection. Existing collections remain unchanged.
- Keys, elements, and values are stored as IR values without string conversion. Stored data is not re-evaluated by collection operations.
- List conversion functions do not promise iteration order.
- Reject malformed constructor inputs, incorrect collection kinds, and unrelated native values using the existing evaluation error mechanism.
- `Void` is a valid key, element, or map value; do not silently discard it.

## Examples

With the module exports and builtins in scope:

```clojure
(def calls empty-map)
(def updated (put calls 42 (:caller "Alice")))
(get updated 42)       ;; (:caller "Alice")
(size calls)           ;; 0: the original map is unchanged
(def active (set-from-list (quote (42 43 42))))
(size active)          ;; 2
(contains? active 42)  ;; true
(remove active 42)     ;; a new native set containing 43
```

Arguments follow ordinary evaluation rules. Quote symbols and lists when using them as literal data keys. Operations do not evaluate stored keys or values again.

## Haskell equality and hashing

Keys and set elements use the existing Haskell `Eq (IR m)` instance and the IR `Hashable` instance. Lists and objects compare structurally; equal dotted symbols hash using their full textual name; positive and negative floating-point zero hash identically. Hashes and iteration order are not a serialization format.

Every IR constructor is accepted. Existing non-reflexive equality remains significant: native values, functions, special forms, evaluables, closures, and floating-point NaN do not compare equal to themselves. These values can be stored, but subsequent equality-based lookup, deduplication, and removal cannot identify them. The same limitation applies to composite keys containing such values. This module does not introduce identity equality for them.

The native wrappers themselves retain the existing opaque native-value equality and serialization behavior. No cross-runtime equality or hash compatibility is required.

## Haskell module organization

`Glue.Lib.Collections` registers the exported functions. Each operation lives in its own `Glue.Lib.Collections.*` module with a named IR value, implementation function, and explicit currying, following `Glue.Lib.List`. `Glue.Lib.Collections.Value` contains the native collection types, wrapping, extraction, and validation helpers.

## Dart implementation

Dart wraps `IMap<Ir, Ir>` and `ISet<Ir>` from `fast_immutable_collections` in `IrNativeValue`. `empty-map` and `empty-set` are `IrEvaluable` values; `map-from-list` and `set-from-list` are ordinary native functions. Updates return new immutable collections.

The public module entry point is `package:glue/lib/collections.dart`. `package:glue/src/lib/collections/value.dart` contains the `CollectionMap` and `CollectionSet` aliases and typed wrapping/extraction helpers. Each operation has its own file under `src/lib/collections`, with explicit native-function currying.

Keys use Dart IR `==` and `hashCode`. Structural values compare by their contents; callable values use identity; native values follow the wrapped Dart value's equality. These are Dart's existing rules and do not need to match Haskell's opaque-value behavior.

The Dart collection tests include seven reproducible randomized properties with 100 cases each, covering immutable updates, map and set round trips, merge precedence, set algebra, and structural key equality/hashing. Additional cases exercise empty evaluable constructors, native keys, `Void`, signed zero, and input errors.
