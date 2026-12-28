# Device identities and label generation

[Studio](../README.md) / [lighting](README.md) / `lighting.marking`

Devices may be shared across branches when their definitions agree. Every physical cable and jumper needs its own pair of sleeve texts.

In endpoint mode, both runs include the same relay channel address. In sequential mode each branch consumes two consecutive numbers. Reordering the inputs changes which runs receive the first pair.

## Module interface

Imports: [`common.records`](../common/records.md), [`marking.rules`](../marking/rules.md), [`validation.rules`](../validation/rules.md).

Exports: `check_ids`, `labels`.

## `check_ids`

Validate the current branch against the full project. Prefixes distinguish loads, automation modules and breakers. A lighting group must occur exactly once. Repeating a relay or breaker is legal when the complete installed record agrees. A conflict is attached to the reused ID, so both versions can be located.

```lisp
(def (check_ids branches path)
    (def load path.load)
    (def unit path.channel.module)
    (def breaker path.breaker)
    (def loads (select (lambda (other) (eq other.load.id load.id)) branches))
    (def modules (select (lambda (other)
        (and (eq other.channel.module.id unit.id) (ne other.channel.module unit))) branches))
    (def breakers (select (lambda (other)
        (and (eq other.breaker.id breaker.id) (ne other.breaker breaker))) branches))
    (flatten (#
        (require (valid_id load.id "L") load.id 'invalid_id 'lighting)
        (require (valid_id unit.id "A") unit.id 'invalid_id 'automation)
        (require (valid_id breaker.id "QF") breaker.id 'invalid_id 'breaker)
        (require (eq (length loads) 1) load.id 'duplicate_id 'lighting)
        (require (eq (length modules) 0) unit.id 'conflicting_id 'automation)
        (require (eq (length breakers) 0) breaker.id 'conflicting_id 'breaker))))
```

## `labels`

For each branch, emit two labels in physical run order: cable first, jumper second. Endpoint mode shares the relay-channel address between those two texts. Sequential mode reserves two adjacent numbers for each branch. The result is a flat list of candidates; the report checks the entire list before releasing it.

```lisp
(def (labels branches policy)
    (def (pair i)
        (def path (head (drop i branches)))
        (def port (concat path.channel.module.id (concat "." (decimal path.channel.index))))
        (def number (+ policy.first (* i 2)))
        (def sequential_mode (eq policy.mode 'sequential))
        (#
            (label path.cable.id (if sequential_mode (decimal number)
                (concat path.load.id (concat "-" port))))
            (label path.jumper.id (if sequential_mode (decimal (+ number 1))
                (concat port (concat "-" path.breaker.id))))))
    (flatten (map pair (range (length branches)))))
```

## Imported by

- [`lighting.rules`](rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
