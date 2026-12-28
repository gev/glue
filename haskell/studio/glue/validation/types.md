# Violations and missing fields

[Studio](../README.md) / [validation](README.md) / `validation.types`

A violation identifies a failed rule. A catalog finding identifies a field still needed for a particular device.

The example returns printable labels as well as a question about the selected breaker. A missing protective connection, in contrast, suppresses the labeling section.

## Module interface

Exports: `Violation`, `MissingData`.

## `Violation`

`:subject` is the affected device, conductor or project ID. `:rule` identifies the failed predicate. `:detail` identifies the field or role involved. Both codes are symbols, so callers can compare results without depending on the language of the CLI.

```lisp
(type Violation (:subject String :rule Symbol :detail Symbol))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:subject` | `String` | Affected device, run or project |
| `:rule` | `Symbol` | Stable rule code |
| `:detail` | `Symbol` | Field, conductor role or other diagnostic detail |

## `MissingData`

`:subject` is the device that needs a catalog value. `:field` is the symbolic field name. A missing value is counted separately and does not by itself suppress labels or set the violation exit status.

```lisp
(type MissingData (:subject String :field Symbol))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:subject` | `String` | Installed device ID |
| `:field` | `Symbol` | Key of the unknown catalog field |

## Imported by

- [`protection.rules`](../protection/rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)
- [`validation.rules`](rules.md)

---

[↑ validation](README.md)
