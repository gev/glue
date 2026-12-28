# Report rendering fixtures

[Studio](../../README.md) / [tests](../README.md) / [lighting](README.md) / `tests.lighting.report_cases`

The synthetic project supplies device data and two report variants to the CLI tests. The host derives its expectations from the branch and policy rather than copying the generated labels.

The jumper appears first, with its breaker endpoint first. The cable cores appear out of order. Correct rendering must still group the connections by physical run and preserve the order within each run.

## Module interface

Imports: [`electrical.types`](../../electrical/types.md), [`automation.types`](../../automation/types.md), [`automation.catalog`](../../automation/catalog.md), [`protection.types`](../../protection/types.md), [`protection.catalog`](../../protection/catalog.md), [`wiring.types`](../../wiring/types.md), [`wiring.catalog`](../../wiring/catalog.md), [`wiring.connections`](../../wiring/connections.md), [`marking.types`](../../marking/types.md), [`lighting.types`](../../lighting/types.md), [`lighting.catalog`](../../lighting/catalog.md), [`lighting.rules`](../../lighting/rules.md).

Exports: `main`.

Private definitions: `sample`.

## `sample`

Build one artificial branch with a chosen relay index, breaker terminal and marking policy. The fixture varies device identities, core order and jumper orientation to expose accidental dependencies on the example project. Return the original path and policy alongside two reports. The invalid variant drops only the jumper, which must suppress all labels while retaining the catalog finding.

```lisp
(def (sample index terminal_name policy)
    (def load (LightingGroup :id "L37" :supply mains :rated_power_w 70.0))
    (def unit (RelayModule :id "A18" :model relay_12))
    (def model (BreakerModel :name "Fixture" :poles 1 :curve c :rated_current_a 10
            :incoming generic_c10.incoming :outgoing (BreakerPort :kind outgoing :terminal terminal_name)))
    (def protection (CircuitBreaker :id "QF52" :model model :required_current_a 10))
    (def line (Cable :id "Cable-X" :spec vvg_3x15 :installation concealed))
    (def wire (Wire :id "Wire-Y" :spec pugv :area_mm2 1.5))
    (def neutral (Bus :id "N94" :role N))
    (def earth (Bus :id "PE68" :role PE))
    (def path (Branch :load load :channel (RelayChannel :module unit :index index)
            :breaker protection :neutral neutral :earth earth :cable line :jumper wire))
    (def (load_pin name) (pin load.id 'supply mains.voltage_v name))
    (def (core i) (Core :cable line :index i))
    (def links (#
            (wire_link wire (pin protection.id 'outgoing 1 terminal_name) (pin unit.id 'contact index 'output))
            (connect (core 3) (load_pin 'PE) (pin earth.id 'distribution 1 'tap))
            (connect (core 1) (load_pin 'L) (pin unit.id 'contact index 'input))
            (connect (core 2) (load_pin 'N) (pin neutral.id 'distribution 1 'tap))))
    (:path path :policy policy :valid (report (# path) links policy)
        :invalid (report (# path) (drop 1 links) policy)))
```

## `main`

Both samples use the same generator. The first uses the last available channel, an alternate terminal and endpoint labels. The second selects a different channel and terminal and starts a numeric sequence. Each row must render both a valid and a broken report, so the two rows exercise four complete outputs.

```lisp
(def main (#
        (sample 12 'terminal_1 (Marking :mode endpoints :first 1))
        (sample 7 'terminal_2 (Marking :mode sequential :first 87))))
```

---

[↑ tests.lighting](README.md)
