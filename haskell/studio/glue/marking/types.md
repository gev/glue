# Marking policy and label records

[Studio](../README.md) / [marking](README.md) / `marking.types`

The internal conductor key identifies a physical run. Its printed text can change without changing any connection rows.

Sequential numbering assigns two adjacent ordinals per branch. Endpoint mode shares the same relay port address between the two runs.

## Module interface

Exports: `MarkingMode`, `Marking`, `Label`.

## `MarkingMode`

Endpoint mode derives text from the device and port identifiers. Sequential mode assigns increasing decimal numbers in branch order, sharing a sequence between cables and jumpers.

```lisp
(type MarkingMode endpoints sequential)
```

## `Marking`

`:mode` selects the generation scheme. `:first` is the initial integer for sequential mode, where it must be positive. The endpoint scheme ignores that number. Renumbering follows the supplied branch order.

```lisp
(type Marking (:mode MarkingMode :first Integer))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:mode` | `MarkingMode` | Label generation policy |
| `:first` | `Integer` | Initial ordinal for sequential mode |

## `Label`

`:conductor` identifies the physical cable or wire. `:start` and `:end` are the texts for its two ends. Keeping separate fields lets the checker describe a mismatch even though the generator normally writes the same text twice.

```lisp
(type Label (:conductor String :start String :end String))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:conductor` | `String` | Physical run ID |
| `:start` | `String` | Text at the first end |
| `:end` | `String` | Text at the other end |

## Imported by

- [`lighting.project`](../lighting/project.md)
- [`marking.rules`](rules.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ marking](README.md)
