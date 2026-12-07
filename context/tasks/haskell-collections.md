# Implement the Haskell collections module

Status: implemented

## Goal

Implement a Haskell collections module providing immutable maps and sets for runtime data, such as incoming calls indexed by ID.

## Requirements

- Export `empty-set` as `Evaluable`, producing a `NativeValue` wrapping an empty Haskell set of `IR Eval` values.
- Export `empty-map` as `Evaluable`, producing a `NativeValue` wrapping an empty Haskell map from `IR Eval` keys to `IR Eval` values.
- Export `set-from-list` and `map-from-list` as native functions for construction from lists.
- Accept any IR value as a map key or set element, including composite values. Do not restrict keys to strings or symbols or convert them to text.
- Use Haskell persistent collections and `Hashable`: `HashSet (IR Eval)` and `HashMap (IR Eval) (IR Eval)` from `unordered-containers`.
- Use the existing `Value`, `hostValue`, and `extractValue` machinery to wrap and extract collections.
- Provide collections through a module without introducing new IR constructors.
- Preserve immutability: collection updates return new collections and leave earlier values usable and unchanged.
- Use Haskell equality and hashing semantics. Matching Dart equality or hash results is not required.

## Collection functions

Arguments below are written in application order. Functions with multiple arguments use the existing native-function currying convention. The collection being queried or transformed comes last, allowing partial application of keys, values, and incoming collections.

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
| `contains? key collection` | Test map-key presence or set-element membership. |
| `remove key collection` | Return a collection without the key or element. A missing key or element leaves its contents unchanged. |
| `clear collection` | Return an empty collection of the same kind. |

### Map functions

| Function | Behavior |
| --- | --- |
| `get key map` | Return the associated IR value, or `Void` if absent. Use `contains?` to distinguish an absent entry from a stored `Void`. |
| `put key value map` | Return a map with the entry inserted or its existing value replaced. |
| `keys map` | Return an IR list of keys. |
| `values map` | Return an IR list of values. |
| `entries map` | Return an IR list of two-element key/value lists. |
| `merge entries collection` | Return a map containing both maps' entries; incoming entries win on equal keys. |

### Set functions

| Function | Behavior |
| --- | --- |
| `add value set` | Return a set including the value. Adding an equal existing element leaves its contents unchanged. |
| `elements set` | Return an IR list of elements. |
| `union elements collection` | Return a set containing elements from either set. |
| `intersection elements collection` | Return a set containing elements present in both sets. |
| `difference exclusions collection` | Return a set containing elements in the collection that are absent from exclusions. |
| `subset? candidate collection` | Return whether every element of the candidate set is present in the collection. |

### Operation semantics

- Every operation producing a map or set returns a `NativeValue` wrapping the corresponding immutable Haskell collection. Existing collections remain unchanged.
- Keys, elements, and values are stored as IR values without string conversion. Stored data is not re-evaluated by collection operations.
- List conversion functions do not promise iteration order.
- Reject malformed constructor inputs, incorrect collection kinds, and unrelated native values using the existing evaluation error mechanism.
- `Void` is a valid key, element, or map value; do not silently discard it.

## Implementation work

- [x] Implement the constructor arguments and input validation specified above.
- [x] Implement hashing for IR values consistent with Haskell key equality. Account for all constructors, nested values, and equal floating-point zeros.
- [x] Document key lookup behavior for values whose existing equality is non-reflexive, including callable and native values. These values are accepted for storage, but retain their existing inability to match in equality-based lookup; no identity equality is introduced.
- [x] Implement the collection constructors and use the existing IR extraction helpers (`getValueFromIR` and `extractValue`).
- [x] Implement the shared, map, and set functions specified above, with one operation per module and explicit currying following `Glue.Lib.List`. Keep `Glue.Lib.Collections` limited to export registration.
- [x] Register the collections module following the existing native-module conventions.
- [x] Add the required Cabal dependencies and module declarations.
- [x] Document constructor and operation usage and the native collection representations.
- [x] Verify native wrapping and extraction, arbitrary IR keys, duplicate handling, missing keys, stored `Void`, map merge precedence, set operations, input errors, and immutability.

## Scope

This task covers the Haskell module, its native collection constructors, and the collection functions listed above. Dart implementation is a separate task.

## References

- [Haskell IR and native value wrappers](../../haskell/glue/src/Glue/IR.hs)
- [Existing native list module](../../haskell/glue/src/Glue/Lib/List.hs)
- [Haskell package configuration](../../haskell/glue/glue.cabal)

## Implementation results

- Module: [Glue.Lib.Collections](../../haskell/glue/src/Glue/Lib/Collections.hs).
- Usage and equality limitations: [Haskell collections](../../spec/standard-library/collections.md).
- Tests: [CollectionsSpec](../../haskell/glue/test/Glue/Lib/CollectionsSpec.hs), including eight QuickCheck properties (100 cases each) and seven integration/edge-case examples.
- Full Haskell suite: 520 examples, zero failures. Cabal's post-test summary write was denied outside the workspace; running the built test executable directly also passed with exit status zero.
