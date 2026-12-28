# Lighting groups and branches

[Studio](../README.md) / [lighting](README.md) / `lighting.types`

One independently switched group is a single load, even if it contains several fixtures. A branch describes its equipment and the buses that should serve it.

The two-group example reuses the same relay unit, breaker and buses. Each load owns a separate channel, cable and jumper.

## Module interface

Imports: [`automation.types`](../automation/types.md), [`electrical.types`](../electrical/types.md), [`protection.types`](../protection/types.md), [`wiring.types`](../wiring/types.md).

Exports: `LightingGroup`, `Branch`.

## `LightingGroup`

`:id` is the project tag for a single aggregate load. `:supply` describes the expected current kind and voltage. `:rated_power_w` is the total rated power in watts for the entire group. One chandelier and several spots can use exactly this representation. The report never multiplies this value by a fixture count.

```lisp
(type LightingGroup (:id String :supply Supply :rated_power_w Float))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Lighting group tag |
| `:supply` | `Supply` | Supply at the load |
| `:rated_power_w` | `Float` | Total group power in watts |

## `Branch`

`:load` is the aggregate load. `:channel` selects one relay channel and `:breaker` identifies its protection. `:cable` is the multicore run and `:jumper` the panel wire. `:neutral` and `:earth` identify the return and protective buses. This record describes the intended arrangement. Actual terminal pairs are supplied separately so the validator can detect omissions and swaps.

```lisp
(type Branch (:load LightingGroup :channel RelayChannel :breaker CircuitBreaker
              :cable Cable :jumper Wire :neutral Bus :earth Bus))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:load` | `LightingGroup` | Aggregate load |
| `:channel` | `RelayChannel` | Allocated relay contact |
| `:breaker` | `CircuitBreaker` | Installed protection |
| `:cable` | `Cable` | Cable to the load |
| `:jumper` | `Wire` | Panel wire |
| `:neutral` | `Bus` | Neutral bus |
| `:earth` | `Bus` | Protective bus |

## Imported by

- [`lighting.project`](project.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
