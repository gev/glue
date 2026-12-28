# Building and comparing connections

[Studio](../README.md) / [wiring](README.md) / `wiring.connections`

A conductor key identifies a connection row. The validator compares the terminal pair only once the key has a unique match.

For the second core of C1, no row means a missing connection. Two matching keys indicate a duplicate. A single row ending at the protective bus instead of the neutral bus has the wrong endpoints.

## Module interface

Imports: [`common.records`](../common/records.md), [`electrical.types`](../electrical/types.md), [`validation.rules`](../validation/rules.md), [`wiring.types`](types.md).

Exports: `pin`, `connect`, `wire_link`, `check_link`.

Private definitions: `same_ends`.

## `pin`

Combine a device ID, port kind, numeric port index and local terminal name into a typed endpoint. For example, a relay input and output share the same channel index but have distinct names.

```lisp
(def (pin device kind index name)
    (Terminal :port (Port :device device :kind kind :index index) :name name))
```

## `connect`

Convert an installed core into a connection row. Capture the cable ID and the core index so later checks can match the row without needing the full product specification. Preserve both supplied ends.

```lisp
(def (connect core a b)
    (Connection :conductor core.cable.id :index core.index :a a :b b))
```

## `wire_link`

A single wire has one conductor at index one. Use the same connection shape as a cable core so missing, duplicate and swapped-end checks apply to both kinds of run.

```lisp
(def (wire_link wire a b)
    (Connection :conductor wire.id :index 1 :a a :b b))
```

## `same_ends`

Compare both complete terminal records in either orientation. Reversing a drawing's traversal should preserve connectivity. Changing just the channel or contact name still changes the terminal.

```lisp
(def (same_ends x y)
    (or (and (eq x.a y.a) (eq x.b y.b))
        (and (eq x.a y.b) (eq x.b y.a))))
```

## `check_link`

Find rows with the expected conductor ID and index. Exactly one match permits an endpoint comparison. Zero matches produce a missing link, and multiple rows produce a duplicate even when their ends agree. The role argument identifies the affected core or jumper in the finding.

```lisp
(def (check_link links expected role)
    (def matches (select (lambda (item)
        (and (eq item.conductor expected.conductor)
             (eq item.index expected.index))) links))
    (if (eq (length matches) 1)
        (require (same_ends (head matches) expected) expected.conductor 'wrong_endpoints role)
        (require false expected.conductor
            (if (eq (length matches) 0) 'missing_connection 'duplicate_connection) role)))
```

## Imported by

- [`lighting.connections`](../lighting/connections.md)
- [`lighting.project`](../lighting/project.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ wiring](README.md)
