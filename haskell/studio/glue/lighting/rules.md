# Project validation and reporting

[Studio](../README.md) / [lighting](README.md) / `lighting.rules`

The project first collects channel assignments, then checks each branch and looks for unowned conductors. The report adds labels and model-specific catalog findings.

Sharing a single breaker can produce one catalog gap for two branches. Reusing the same channel produces a finding for each owner and withholds labels for the entire project.

## Module interface

Imports: [`automation.rules`](../automation/rules.md), [`common.records`](../common/records.md), [`marking.rules`](../marking/rules.md), [`protection.rules`](../protection/rules.md), [`validation.rules`](../validation/rules.md), [`wiring.rules`](../wiring/rules.md), [`lighting.catalog`](catalog.md), [`lighting.connections`](connections.md), [`lighting.marking`](marking.md).

Exports: `validate`, `report`.

Private definitions: `check_branch`.

## `check_branch`

Check one branch with the complete channel allocation and link table. Relay and protection rules receive the selected equipment. Supply, jumper product, required core count and permitted installations come from lighting policy. The checks run in a stable order and return all findings, including connection errors after an equipment error.

```lisp
(def (check_branch channels links path)
    (def load path.load)
    (flatten (#
        (check_channel channels path.channel load)
        (check_breaker path.breaker breaker_requirement)
        (require (eq load.supply mains) load.id 'supply_mismatch 'supply)
        (check_wire path.jumper jumper_spec)
        (require (> load.rated_power_w 0) load.id 'invalid_power 'rated_power_w)
        (check_cable path.cable (length lighting_cores) cable_uses)
        (check_connections links path))))
```

## `validate`

Validate the topology across the project. Reject an empty branch list explicitly. Otherwise compare device identities, then validate each branch and finally look for unexpected or shared conductors. This last pass catches submitted rows that no expected connection would ever request.

```lisp
(def (validate branches links)
    (def channels (each (lambda (item) item.channel) branches))
    (if (eq (length branches) 0)
        (require false "project" 'empty_project 'branches)
        (flatten (#
            (each (lambda (path) (check_ids branches path)) branches)
            (each (lambda (path) (check_branch channels links path)) branches)
            (each (lambda (item) (known_link branches item)) links)))))
```

## `report`

Assemble the CLI report. Generate candidate sleeve labels and apply the project, numbering and uniqueness checks. Return the original connection rows for display. Any violation suppresses generated labels. Missing catalog fields are collected independently, so a missing capacity can coexist with printable labels. Findings remain in branch order.

```lisp
(def (report branches links policy)
    (def marks (labels branches policy))
    (def (first_use i)
        (def path (head (drop i branches)))
        (def earlier (select (lambda (item) (eq item.breaker.id path.breaker.id)) (take i branches)))
        (if (eq (length earlier) 0) (missing_data path.breaker) (range 0)))
    (def issues (flatten (#
        (validate branches links)
        (require (or (eq policy.mode 'endpoints) (> policy.first 0))
            "project" 'invalid_number 'first)
        (check_labels marks))))
    (:violations issues
     :connections links
     :labels (if (eq (length issues) 0) marks (range 0))
     :missing (flatten (map first_use (range (length branches))))))
```

## Imported by

- [`main`](../main.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
