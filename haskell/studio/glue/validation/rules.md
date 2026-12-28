# Turning a condition into a finding

[Studio](../README.md) / [validation](README.md) / `validation.rules`

Each check produces a list so that callers can merge independent results without stopping at the first failure.

For an absent jumper, the caller passes a false condition together with the wire ID, a missing-connection code and the jumper role.

## Module interface

Imports: [`validation.types`](types.md).

Exports: `require`.

## `require`

A true condition returns the empty list. A false condition creates one violation. The subject identifies the affected object. The rule selects the CLI message, and the detail identifies the failed field or conductor role. Returning a list in both cases lets callers collect multiple failures in one pass.

```lisp
(def (require condition subject rule detail)
    (if condition (range 0) (# (Violation :subject subject :rule rule :detail detail))))
```

## Imported by

- [`automation.rules`](../automation/rules.md)
- [`lighting.connections`](../lighting/connections.md)
- [`lighting.marking`](../lighting/marking.md)
- [`lighting.rules`](../lighting/rules.md)
- [`marking.rules`](../marking/rules.md)
- [`protection.rules`](../protection/rules.md)
- [`wiring.connections`](../wiring/connections.md)
- [`wiring.rules`](../wiring/rules.md)

---

[↑ validation](README.md)
