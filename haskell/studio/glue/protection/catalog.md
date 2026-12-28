# Circuit breaker catalog

[Studio](../README.md) / [protection](README.md) / `protection.catalog`

The example contains a generic project model and a separate product card. Only the product card has a model-specific breaking capacity record.

In C10 the letter specifies the trip curve and the number gives nominal current in amperes. The missing field in the sample report is measured in kiloamperes.

## Module interface

Imports: [`protection.types`](types.md).

Exports: `breaker_series`, `breaking_options_ka`, `nb1_c6`, `generic_c10`, `breaking_capacities`.

Private definitions: `breaker_in`, `breaker_out`, `nb1_rating`.

## `breaker_series`

The family names identify alternatives in the reference material. The missing-data query looks up a specific model record rather than matching a substring of a series name.

```lisp
(def breaker_series (# "NXB-63S" "NXB-63" "NXB-63H"))
```

## `breaking_options_ka`

Possible values of breaking capacity expressed in kiloamperes. Even a single available choice in this list would not establish a model-to-capacity association.

```lisp
(def breaking_options_ka (# 4.5 6 10))
```

## `breaker_in`

The reference drawing names the incoming side and its first numbered terminal. Tests reuse this identifier to distinguish a connection on the wrong side from an absent connection.

```lisp
(def breaker_in (BreakerPort :kind incoming :terminal terminal_1))
```

## `breaker_out`

The outgoing side carries the second numbered terminal in the catalog example. Endpoint validation reads the selected model's port, so another model may supply a different terminal.

```lisp
(def breaker_out (BreakerPort :kind outgoing :terminal terminal_2))
```

## `nb1_c6`

The separate product card describes a single-pole device with a lower rated current than the example project requests. Tests deliberately select this entry to exercise a current mismatch while retaining the same ports.

```lisp
(def nb1_c6 (BreakerModel :name "CHINT NB1-63" :poles 1 :incoming breaker_in :outgoing breaker_out
    :rated_current_a 6 :curve c))
```

## `nb1_rating`

An explicit rating associated with the product-card model. The number here is in kA. It is independent of the model's nominal current in A even if the numeric values happen to coincide.

```lisp
(def nb1_rating (BreakingCapacity :model nb1_c6 :ka 6))
```

## `generic_c10`

A generic model captures the requested current, pole count and trip curve. The description provides a port map for testing. A specific product's breaking capacity is still unknown.

```lisp
(def generic_c10 (BreakerModel :name "Generic C10" :poles 1 :incoming breaker_in :outgoing breaker_out
    :rated_current_a 10 :curve c))
```

## `breaking_capacities`

Lookup rows keyed by complete breaker models. Only the model supported by the separate catalog fact has a row. A missing row is reported once per installed breaker ID.

```lisp
(def breaking_capacities (# nb1_rating))
```

## Imported by

- [`lighting.project`](../lighting/project.md)
- [`protection.rules`](rules.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ protection](README.md)
