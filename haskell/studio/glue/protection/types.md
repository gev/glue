# Breaker models and project requirements

[Studio](../README.md) / [protection](README.md) / `protection.types`

The project describes a required trip curve and number of poles. Each installed breaker adds a required current and a selected model.

When replacing the model, keep the required current unchanged. This makes the comparison detect a departure from the original project requirement.

## Module interface

Imports: [`electrical.types`](../electrical/types.md).

Exports: `BreakerRequirement`, `TripCurve`, `BreakerPort`, `BreakerModel`, `BreakingCapacity`, `CircuitBreaker`.

## `TripCurve`

The lowercase symbols denote the B, C and D trip curves. The project selects its required curve explicitly. This enum carries no timing calculation. For example, the lighting policy selects the middle alternative. A model with the same current rating but a different curve fails the combined pole-and-curve check.

```lisp
(type TripCurve b c d)
```

## `BreakerRequirement`

`:poles` specifies the required pole count and `:curve` the required trip curve for a project. The current requirement varies by circuit and is recorded on the installed breaker instead.

```lisp
(type BreakerRequirement (:poles Integer :curve TripCurve))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:poles` | `Integer` | Required pole count |
| `:curve` | `TripCurve` | Required trip curve |

## `BreakerPort`

`:kind` identifies the side of the breaker. `:terminal` gives the terminal on that side. The port index and the printed terminal number are separate identifiers; the connection rule compares both.

```lisp
(type BreakerPort (:kind PortKind :terminal TerminalName))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:kind` | `PortKind` | Side of the breaker |
| `:terminal` | `TerminalName` | Local terminal on this side |

## `BreakerModel`

`:name` identifies the catalog entry. `:poles` counts poles, `:rated_current_a` is rated current in amperes and `:curve` is the trip curve. `:incoming` and `:outgoing` carry the two port definitions. Changing a terminal changes the endpoint expected by the wiring rule.

```lisp
(type BreakerModel (:name String :poles Integer :rated_current_a Integer
                    :curve TripCurve :incoming BreakerPort :outgoing BreakerPort))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Model designation |
| `:poles` | `Integer` | Number of poles |
| `:rated_current_a` | `Integer` | Nominal current in amperes |
| `:curve` | `TripCurve` | Trip characteristic |
| `:incoming` | `BreakerPort` | Input port |
| `:outgoing` | `BreakerPort` | Output port |

## `BreakingCapacity`

`:model` is the complete model record used for equality in the catalog lookup. `:ka` is the breaking capacity in kiloamperes. Keeping this fact separate lets the validator distinguish unknown capacity from a measured value of zero.

```lisp
(type BreakingCapacity (:model BreakerModel :ka Number))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:model` | `BreakerModel` | Exact breaker model |
| `:ka` | `Number` | Breaking capacity in kiloamperes |

## `CircuitBreaker`

`:id` identifies one installed breaker. `:model` is the selected model. `:required_current_a` is the current in amperes required by the design. Saving both values allows a mismatch to be reported even if every connection is present.

```lisp
(type CircuitBreaker (:id String :model BreakerModel :required_current_a Integer))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed breaker tag |
| `:model` | `BreakerModel` | Selected product |
| `:required_current_a` | `Integer` | Project current requirement in amperes |

## Imported by

- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`protection.catalog`](catalog.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ protection](README.md)
