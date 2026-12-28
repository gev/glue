# Project requirements for lighting

[Studio](../README.md) / [lighting](README.md) / `lighting.catalog`

This catalog states which products and combinations the lighting example accepts. Other projects can supply different policy records to the shared checks.

When adding an alternative cable, choose the actual product, add a permitted combination with the installation method and check that its core count matches the role plan.

## Module interface

Imports: [`electrical.types`](../electrical/types.md), [`protection.types`](../protection/types.md), [`wiring.types`](../wiring/types.md), [`wiring.catalog`](../wiring/catalog.md).

Exports: `breaker_requirement`, `jumper_spec`, `mains`, `lighting_cores`, `cable_uses`.

## `mains`

Expected supply at each load. The current kind and nominal voltage must match the group's supply. Exact equality with this value and the contact voltage interval are independent checks.

```lisp
(def mains (Supply :kind ac :voltage_v 220))
```

## `breaker_requirement`

The specified pole count and curve apply to every branch in this example. The required current is a separate per-breaker input. A different project can pass its own requirement to the protection rule.

```lisp
(def breaker_requirement (BreakerRequirement :poles 1 :curve c))
```

## `jumper_spec`

Choose one wire specification from the wiring catalog for the panel jumper. This alias gives the rule a project requirement independent of the product picked by the designer.

```lisp
(def jumper_spec pugv)
```

## `lighting_cores`

The three rows are the project's core plan. The index identifies a physical core, the role selects a route, and the color provides the documentation convention. The number of rows sets the required core count. Changing a color alone does not change an endpoint.

```lisp
(def lighting_cores (#
    (CoreUse :index 1 :role L :color brown)
    (CoreUse :index 2 :role N :color blue)
    (CoreUse :index 3 :role PE :color yellow_green)))
```

## `cable_uses`

Permitted pairs of cable specification and installation method. Both examples use the same installation. A new combination must be recorded explicitly even if its product family already appears in the shared catalog.

```lisp
(def cable_uses (#
    (CableUse :spec vvg_3x15 :installation concealed)
    (CableUse :spec nym_3x15 :installation concealed)))
```

## Imported by

- [`lighting.connections`](connections.md)
- [`lighting.project`](project.md)
- [`lighting.rules`](rules.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ lighting](README.md)
