# Cables, wires and connections

The catalog describes products. A project assigns each installed run an
identifier. A cable contributes one connection per core, while a panel
jumper contributes a single row.

| Module | Responsibility |
| --- | --- |
| [wiring.types](types.md) | Material, installation, product family, specification, run, core and endpoints |
| [wiring.catalog](catalog.md) | Product families, sizes and reference ranges |
| [wiring.connections](connections.md) | Terminal constructors, link matching and endpoint comparison |
| [wiring.rules](rules.md) | Wire specification, core count and cable installation policy |
| [wiring.trace](trace.md) | Core lookup and shortest paths between terminals |

## Locating a core

The keys for the example cable are C1/1, C1/2 and C1/3. The jumper uses
W1/1. Each expected key must have exactly one observed row. A unique match
lets the validator compare both terminal addresses in either orientation.

The [lighting catalog](../lighting/catalog.md) supplies the core plan and
permitted combinations. The [lighting connection rules](../lighting/connections.md)
also check the reverse direction. Each observed key must belong to exactly
one branch.

---

[↑ Studio](../README.md)
