# Identifier and label checks

[Studio](../README.md) / [marking](README.md) / `marking.rules`

Device identifiers must follow a prefix convention. Label records have two independent checks: the printed ends agree and each run owns its text exclusively.

If a cable and a jumper share a number, both owners receive findings. This gives the reader both conductor keys needed to locate the collision.

## Module interface

Imports: [`common.records`](../common/records.md), [`marking.types`](types.md), [`validation.rules`](../validation/rules.md).

Exports: `valid_id`, `label`, `check_labels`.

## `valid_id`

Accept an exact, case-sensitive prefix followed by a positive decimal ordinal with no leading zero. The suffix must contain at least one character. Digit membership uses the ASCII alphabet, so whitespace, signs and letters do not pass. This predicate checks spelling only; the caller checks uniqueness.

```lisp
(def (valid_id id prefix)
    (def suffix (drop (length prefix) id))
    (def (digit ch) (eq (length (filter (lambda (x) (eq x ch)) "0123456789")) 1))
    (and (eq (take (length prefix) id) prefix)
        (and (> (length suffix) 0)
            (and (ne (take 1 suffix) "0")
                 (eq (length (filter digit suffix)) (length suffix))))))
```

## `label`

Produce a label for one conductor ID with identical text at both ends. The ID is the join key for the connection table. It stays fixed even if the text is changed from endpoint names to a serial number.

```lisp
(def (label id text) (Label :conductor id :start text :end text))
```

## `check_labels`

Check all marks in input order. Compare each start with its end and count occurrences of its start text across the full list. A repeated text is reported for every affected conductor. A mark with different ends can also have a duplicate start.

```lisp
(def (check_labels marks)
    (def (check_mark mark)
        (def peers (select (lambda (other) (eq other.start mark.start)) marks))
        (flatten (#
            (require (eq mark.start mark.end) mark.conductor 'label_mismatch 'ends)
            (require (eq (length peers) 1) mark.conductor 'duplicate_label 'mark))))
    (flatten (each check_mark marks)))
```

## Imported by

- [`lighting.marking`](../lighting/marking.md)
- [`lighting.rules`](../lighting/rules.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ marking](README.md)
