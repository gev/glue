# The living room project

[Studio](../README.md) / [lighting](README.md) / `lighting.project`

This module places the intended branch next to the observed connection schedule. The device declarations and terminal rows are independent inputs to the validator.

Change only the assigned channel from one to two. The assignment is in range, but the observed phase and jumper still address the first channel. Expect two endpoint mismatches.

## Module interface

Imports: [`automation.types`](../automation/types.md), [`automation.catalog`](../automation/catalog.md), [`electrical.types`](../electrical/types.md), [`marking.types`](../marking/types.md), [`protection.types`](../protection/types.md), [`protection.catalog`](../protection/catalog.md), [`wiring.types`](../wiring/types.md), [`wiring.catalog`](../wiring/catalog.md), [`wiring.connections`](../wiring/connections.md), [`lighting.types`](types.md), [`lighting.catalog`](catalog.md).

Exports: `living_room`, `relay`, `channel`, `breaker`, `cable`, `jumper`, `neutral`, `earth`, `branch`, `branches`, `connections`, `marking`.

## `living_room`

The aggregate lighting load represents an entire group, regardless of the fixture count. Its ID is the external device tag. Its supply comes from project policy and the floating-point power is the total in watts. The lighting rules require the declared power to be positive.

```lisp
(def living_room (LightingGroup :id "L1" :supply mains :rated_power_w 500.0))
```

## `relay`

One installed relay identified by the automation prefix. The model comes from the device catalog. Additional loads on this same module must refer to the same module record and reserve distinct channel numbers.

```lisp
(def relay (RelayModule :id "A1" :model relay_12))
```

## `channel`

Allocate the first channel of the installed module. The channel number also appears in the relay port address and in both endpoint-derived labels. When editing the channel, compare it with both rows that refer to the relay.

```lisp
(def channel (RelayChannel :module relay :index 1))
```

## `breaker`

The project requests the current shown on this branch. The generic model meets the nominal requirement but has no model-specific breaking capacity record. That is why the default report can contain a missing parameter and zero violations.

```lisp
(def breaker (CircuitBreaker :id "QF1" :model generic_c10 :required_current_a 10))
```

## `cable`

One physical cable selected from the wiring catalog. The run carries three connection rows but receives one label at each end. Installation is an example project choice checked against the paired cable policy.

```lisp
(def cable (Cable :id "C1" :spec vvg_3x15 :installation concealed))
```

## `jumper`

The short panel wire has its own conductor key, material specification and area in square millimetres. Its single connection links the selected contact to the breaker port named by the source table.

```lisp
(def jumper (Wire :id "W1" :spec pugv :area_mm2 1.5))
```

## `neutral`

The neutral bus is an installed object with its own tag. The N role tells the validator what this object is meant to do. The connection table independently identifies which tap receives the neutral core.

```lisp
(def neutral (Bus :id "N1" :role N))
```

## `earth`

The protective bus has a separate role and terminal address. A link to its tap must match the PE core expected by the project. Its ID may be shared by multiple branches of the same project.

```lisp
(def earth (Bus :id "PE1" :role PE))
```

## `branch`

Assemble the intended line from the load, selected channel, protective device, two runs and two buses. The branch states which objects belong together; the connection rows describe the actual pins supplied for checking.

```lisp
(def branch (Branch :load living_room :channel channel :breaker breaker
    :cable cable :jumper jumper :neutral neutral :earth earth))
```

## `branches`

The report and [queries](queries.md) use this ordered list of assignments.
Add every branch here and record its terminations in the shared table.

```lisp
(def branches
    (# branch)
)
```

## `connections`

The two project tables provide four physical links. The first three rows belong to one cable, with indices matching the role table. The fourth is a single jumper. Explicit device names keep this input independent of the calculated routes. Each row can be reversed without changing validation.

```lisp
(def connections (#
    (connect (Core :cable cable :index 1) (pin "L1" 'supply 220 'L)  (pin "A1" 'contact 1 'input))
    (connect (Core :cable cable :index 2) (pin "L1" 'supply 220 'N)  (pin "N1" 'distribution 1 'tap))
    (connect (Core :cable cable :index 3) (pin "L1" 'supply 220 'PE) (pin "PE1" 'distribution 1 'tap))
    (wire_link jumper (pin "A1" 'contact 1 'output) (pin "QF1" 'outgoing 1 'terminal_2))))
```

## `marking`

Choose the sleeve scheme for the report. Endpoint mode derives both texts from the device and channel IDs. To use one numeric sequence across cables and jumpers, switch to sequential mode and supply the first positive number.

```lisp
(def marking (Marking :mode endpoints :first 1))
```

## Imported by

- [`main`](../main.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
