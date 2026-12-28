# Wire and cable acceptance

[Studio](../README.md) / [wiring](README.md) / `wiring.rules`

These rules compare an installed run with the policy supplied by the caller. The shared catalog supports different core plans and installation methods.

If you change only the installation method of an approved three-core cable, the core count still matches but the permitted combination may disappear.

## Module interface

Imports: [`common.records`](../common/records.md), [`validation.rules`](../validation/rules.md).

Exports: `check_wire`, `check_cable`.

## `check_wire`

Compare the complete wire specification, including its material, with the requested product. A mismatch is attributed to the actual wire ID. This check is independent of the jumper endpoint comparison and the example wire area.

```lisp
(def (check_wire wire spec)
    (require (eq wire.spec spec) wire.id 'unsupported_wire 'spec))
```

## `check_cable`

The cores argument is the number of roles in the selected core plan. The uses list provides acceptable product and installation pairs. Report the core count first and the missing combination second. A single cable can fail both checks.

```lisp
(def (check_cable cable cores uses)
    (def allowed (select (lambda (entry)
        (and (eq entry.spec cable.spec) (eq entry.installation cable.installation))) uses))
    (flatten (#
        (require (eq cable.spec.cores cores) cable.id 'wrong_core_count 'cores)
        (require (> (length allowed) 0) cable.id 'unsupported_cable 'installation))))
```

## Imported by

- [`lighting.rules`](../lighting/rules.md)

---

[↑ wiring](README.md)
