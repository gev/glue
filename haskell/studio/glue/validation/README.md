# Validation results

[validation.types](types.md) defines the findings consumed by Glue tests
and the CLI renderer in `haskell/studio/src/Report.hs`.

| Record | Fields | Example |
| --- | --- | --- |
| `Violation` | Subject, rule code and detail | C1 is missing the PE connection |
| `MissingData` | Subject and field key | QF1 needs a breaking capacity value |

## Combining checks

The `require` helper in [validation.rules](rules.md) returns an empty list
when the condition holds and a singleton violation otherwise. The caller
flattens the lists in check order. A model mismatch and a missing jumper
can therefore appear together.

The [lighting report](../lighting/rules.md) puts violations in `:violations`
and suppresses labels when that list is nonempty. Catalog gaps go to
`:missing`. A project with only missing catalog fields keeps its labels.

---

[↑ Studio](../README.md)
