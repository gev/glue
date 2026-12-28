# Relay catalog

[Studio](../README.md) / [automation](README.md) / `automation.catalog`

This module separates electronics supply, control and switching contacts. The installed device supplies the project ID. The catalog supplies a port template for each channel.

Follow the contact pair through the model. The first terminal receives the phase core. The second terminal is the expected endpoint of the jumper.

## Module interface

Imports: [`automation.types`](types.md), [`electrical.types`](../electrical/types.md).

Exports: `automation_models`, `relay_power`, `relay_control`, `relay_contact`, `relay_12`.

## `automation_models`

Family names from the project reference, in display order. They share the automation identifier prefix. A name in this list supplies no channel count or terminal layout by itself.

```lisp
(def automation_models (# "Relay 12" "Dim 12" "Hub 4" "Mix 12|6" "SRV" "Led12"))
```

## `relay_power`

The two supply terminals belong to the relay electronics. The first is the positive DC connection and the second is its return. The load supply is modeled separately.

```lisp
(def relay_power (PortSpec :kind power :first plus_24v :second GND))
```

## `relay_control`

The ordered pair names the A and B terminals of the RS-485 interface. This describes the available port. There are no control messages or address assignments in the branch.

```lisp
(def relay_control (PortSpec :kind rs485 :first A :second B))
```

## `relay_contact`

Each channel repeats this contact pair. The route table expects the first name on the load side. The jumper rule takes the second name from the model. Reversing a connection record preserves these names.

```lisp
(def relay_contact (PortSpec :kind contact :first input :second output))
```

## `relay_12`

Relay catalog row used by the example. Channel count bounds the channel selector. The module supply describes its own electronics; the lower and upper voltages apply to the switched load. The AC and DC flags are tested separately. The current rating is stored for reference and is not compared with an inferred load current.

```lisp
(def relay_12 (RelayModel :name "Korolab Relay 12" :channels 12
    :power relay_power :power_supply (Supply :kind dc :voltage_v 24)
    :control relay_control :contact relay_contact :switches_ac true :switches_dc true
    :min_voltage_v 24 :max_voltage_v 230 :max_current_a 15))
```

## Imported by

- [`lighting.project`](../lighting/project.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ automation](README.md)
