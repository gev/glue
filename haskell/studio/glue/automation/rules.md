# Relay channel validation

[Studio](../README.md) / [automation](README.md) / `automation.rules`

Channel selection depends on the entire allocation list. Load compatibility depends on the switched voltage and the kind of current.

On a twelve-channel unit, channels 1 and 2 can serve distinct loads. Assigning both to 1 produces two occupancy findings. A single assignment to 13 fails the range check even when its connection rows agree.

## Module interface

Imports: [`common.records`](../common/records.md), [`validation.rules`](../validation/rules.md).

Exports: `check_channel`.

## `check_channel`

The channels argument includes the current assignment. Compare module ID and channel index together to find conflicting allocations. Then compare the load supply with the voltage limits and switching flags on the selected relay. Return ordered findings for the load. The channel number, ownership, voltage and current kind are independent checks, so a single load can produce several findings.

```lisp
(def (check_channel channels channel load)
    (def model channel.module.model)
    (def peers (select (lambda (other)
        (and (eq other.module.id channel.module.id)
             (eq other.index channel.index))) channels))
    (flatten (#
        (require (and (>= channel.index 1) (<= channel.index model.channels))
            load.id 'unknown_channel 'channel)
        (require (eq (length peers) 1) load.id 'channel_in_use 'channel)
        (require (and (>= load.supply.voltage_v model.min_voltage_v)
                      (<= load.supply.voltage_v model.max_voltage_v))
            load.id 'relay_voltage_mismatch 'voltage_v)
        (require (if (eq load.supply.kind 'ac) model.switches_ac model.switches_dc)
            load.id 'relay_current_kind_mismatch 'kind))))
```

## Imported by

- [`lighting.rules`](../lighting/rules.md)

---

[↑ automation](README.md)
