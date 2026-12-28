# Electrical supplies, ports and terminals

[Studio](../README.md) / [electrical](README.md) / `electrical.types`

A device ID selects the physical unit. A port locates a particular interface and a terminal selects a position within it.

The input and output of a relay channel share a port. A change to either the module or the terminal changes the endpoint used by the link comparison.

## Module interface

Exports: `CurrentKind`, `Role`, `PortKind`, `TerminalName`, `Supply`, `Port`, `Terminal`, `PortSpec`, `Bus`.

## `CurrentKind`

Distinguish AC and DC supplies. The relay check selects the matching switching capability using this value; a voltage alone cannot identify the current kind.

```lisp
(type CurrentKind ac dc)
```

## `Role`

L, N and PE describe the function of a core or a bus. Two links can terminate at the same kind of tap and still serve different roles. The branch chooses a specific bus for each.

```lisp
(type Role L N PE)
```

## `PortKind`

The port kind qualifies the numeric index. The same index may identify a load supply, a switched contact, a breaker side or a bus tap. Power and serial communication belong to the automation module itself. Supply addresses the load, contact selects one switched pair, incoming and outgoing identify the two breaker sides, distribution identifies a bus tap, power belongs to the device electronics and the final kind identifies the serial interface.

```lisp
(type PortKind supply contact incoming outgoing distribution power rs485)
```

## `TerminalName`

Names are local to a port. L, N and PE are load terminals. Input and output form a contact pair. A tap belongs to a bus. Numbered terminals identify breaker connections. The remaining names describe panel power and the two serial lines. The positive and return contacts identify the low-voltage supply pair. A and B label the differential communication pair. These names are case-sensitive symbols. A terminal name accepted by the enum is checked against the selected device by the topology rule.

```lisp
(type TerminalName L N PE input output tap terminal_1 terminal_2 plus_24v GND A B)
```

## `Supply`

`:kind` selects the current kind. `:voltage_v` stores nominal volts as an integer. A load carries its own supply so the project can compare it with the specified mains and with the relay contact range.

```lisp
(type Supply (:kind CurrentKind :voltage_v Integer))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:kind` | `CurrentKind` | AC or DC |
| `:voltage_v` | `Integer` | Supply voltage in volts |

## `Port`

`:device` is the project device ID, `:kind` the port function and `:index` its integer key. The lighting example uses the nominal voltage for a supply, the channel number for a contact and one for the bus or breaker port. These keys have different meanings.

```lisp
(type Port (:device String :kind PortKind :index Integer))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:device` | `String` | Device ID |
| `:kind` | `PortKind` | Port function |
| `:index` | `Integer` | Local port index |

## `Terminal`

`:port` identifies the owning device and port. `:name` selects a contact within it. Equality includes both fields, so moving a contact to a different device changes the endpoint even if its printed name stays the same.

```lisp
(type Terminal (:port Port :name TerminalName))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:port` | `Port` | Parent port |
| `:name` | `TerminalName` | Local contact name |

## `PortSpec`

A two-contact template shared by all instances of a model. `:kind` describes the interface. `:first` and `:second` preserve the catalog's order. Instantiate a concrete port with a device ID and index before addressing either terminal.

```lisp
(type PortSpec (:kind PortKind :first TerminalName :second TerminalName))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:kind` | `PortKind` | Interface type |
| `:first` | `TerminalName` | First terminal in the pair |
| `:second` | `TerminalName` | Second terminal in the pair |

## `Bus`

`:id` identifies the physical distribution point. `:role` distinguishes the function of that bus. Several branches may refer to a common bus. The example uses one tap address per bus and does not model individual tap occupancy.

```lisp
(type Bus (:id String :role Role))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Bus ID |
| `:role` | `Role` | Conductor role served by this bus |

## Imported by

- [`automation.catalog`](../automation/catalog.md)
- [`automation.types`](../automation/types.md)
- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`protection.types`](../protection/types.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`wiring.connections`](../wiring/connections.md)
- [`wiring.types`](../wiring/types.md)

---

[↑ electrical](README.md)
