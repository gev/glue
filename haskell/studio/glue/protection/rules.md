# Breaker checks and missing data

[Studio](../README.md) / [protection](README.md) / `protection.rules`

Check the selected breaker against the project requirement and look up the catalog capacity separately.

The generic C10 satisfies the specified current and lacks a capacity row. The C6 fixture has a known capacity but fails the 10 A current check.

## Module interface

Imports: [`common.records`](../common/records.md), [`protection.catalog`](catalog.md), [`validation.types`](../validation/types.md), [`validation.rules`](../validation/rules.md).

Exports: `check_breaker`, `missing_data`.

## `check_breaker`

Compare both the pole count and the trip curve against spec as one finding. Compare nominal current in amperes with the installed breaker's requested value as a second finding. Exact equality is a project constraint. No trip time or short-circuit calculation is performed.

```lisp
(def (check_breaker breaker spec)
    (flatten (#
        (require (and (eq breaker.model.poles spec.poles) (eq breaker.model.curve spec.curve))
            breaker.id 'breaker_spec_mismatch 'poles_or_curve)
        (require (eq breaker.model.rated_current_a breaker.required_current_a)
            breaker.id 'rated_current_mismatch 'rated_current_a))))
```

## `missing_data`

Look up the selected model by structural equality in the capacity catalog. Any matching row satisfies the presence check. With no row, return one missing-data record against the installed ID. The project report handles a breaker used by multiple loads only once.

```lisp
(def (missing_data breaker)
    (def ratings (select (lambda (rating) (eq rating.model breaker.model)) breaking_capacities))
    (if (eq (length ratings) 0)
        (# (MissingData :subject breaker.id :field 'breaking_capacity_ka))
        (range 0)))
```

## Imported by

- [`lighting.rules`](../lighting/rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ protection](README.md)
