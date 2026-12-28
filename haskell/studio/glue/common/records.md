# Traversing lists of records

[Studio](../README.md) / [common](README.md) / `common.records`

These helpers preserve input order and symbol-valued record fields when applying a callback.

Consider two equal connection rows. Filtering must preserve both of them so the caller can detect a duplicate instead of receiving an apparently unique result.

## Module interface

Exports: `each`, `select`.

## `each`

Call fn once per row in input order. The list binding currently re-evaluates record fields when applying a callback directly. Mapping the integer indices and passing the selected record through a local expression keeps enum symbols intact. The result has one element per row. An empty input makes no calls.

```lisp
(def (each fn rows)
    (map (lambda (i) (fn (head (drop i rows)))) (range (length rows))))
```

## `select`

Keep every row for which predicate returns true, preserving order and duplicates. Each match contributes a singleton list and each rejection contributes an empty list. Flattening those lists preserves the count used by the ownership and uniqueness checks.

```lisp
(def (select predicate rows)
    (flatten (each (lambda (row) (if (predicate row) (# row) (range 0))) rows)))
```

## Imported by

- [`automation.rules`](../automation/rules.md)
- [`lighting.connections`](../lighting/connections.md)
- [`lighting.marking`](../lighting/marking.md)
- [`lighting.rules`](../lighting/rules.md)
- [`marking.rules`](../marking/rules.md)
- [`protection.rules`](../protection/rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)
- [`wiring.connections`](../wiring/connections.md)
- [`wiring.rules`](../wiring/rules.md)

---

[↑ common](README.md)
