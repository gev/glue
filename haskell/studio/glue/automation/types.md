# Relay models, modules and channels

[Studio](../README.md) / [automation](README.md) / `automation.types`

The model defines a product. A module places that product in the project. A channel points to one contact pair of the installed module.

For A1.1 the first component is the module ID and the final digit selects the first channel. A second unit of the same model can also use its own first channel.

## Module interface

Imports: [`electrical.types`](../electrical/types.md).

Exports: `RelayModel`, `RelayModule`, `RelayChannel`.

## `RelayModel`

`:name` is the catalog designation and `:channels` the upper bound for one-based channel numbers. `:power` and `:control` describe the auxiliary interfaces. `:contact` is the pair of switched terminals repeated on each channel. `:power_supply` belongs to the module electronics. `:switches_ac` and `:switches_dc` select the supported load current kinds. `:min_voltage_v` and `:max_voltage_v` bound the contact voltage in volts, inclusively. `:max_current_a` records the contact rating in amperes. Validation currently compares voltage and current kind only.

```lisp
(type RelayModel (:name String :channels Integer
                  :power PortSpec :control PortSpec :contact PortSpec
                  :power_supply Supply :switches_ac Bool :switches_dc Bool
                  :min_voltage_v Integer :max_voltage_v Integer :max_current_a Number))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Product name |
| `:channels` | `Integer` | Number of one-based channels |
| `:power` | `PortSpec` | Auxiliary power terminals |
| `:control` | `PortSpec` | Communications pair |
| `:contact` | `PortSpec` | Per-channel contact template |
| `:power_supply` | `Supply` | Supply for the electronics |
| `:switches_ac` | `Bool` | AC switching capability |
| `:switches_dc` | `Bool` | DC switching capability |
| `:min_voltage_v` | `Integer` | Lower switching limit in volts |
| `:max_voltage_v` | `Integer` | Upper switching limit in volts |
| `:max_current_a` | `Number` | Contact current rating in amperes |

## `RelayModule`

`:id` is the project tag shared by all references to this installed unit. `:model` supplies its capabilities. Two units of the same model can both use channel one because their IDs differ. Reusing an ID with different model data gives an identity conflict.

```lisp
(type RelayModule (:id String :model RelayModel))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed unit ID |
| `:model` | `RelayModel` | Catalog entry |

## `RelayChannel`

`:module` refers to the installed device and `:index` selects a channel, counting from one. The pair is the allocation key. An integer outside the model range is representable so validation can report the offending load.

```lisp
(type RelayChannel (:module RelayModule :index Integer))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:module` | `RelayModule` | Installed module |
| `:index` | `Integer` | One-based channel number |

## Imported by

- [`automation.catalog`](catalog.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ automation](README.md)
