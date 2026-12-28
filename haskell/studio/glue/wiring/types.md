# From product family to installed core

[Studio](../README.md) / [wiring](README.md) / `wiring.types`

An installed cable has one ID and multiple physical cores. The pair of conductor ID and index identifies a connection independently of the two ends.

For C1/2, look up cable C1, then its specification and family. The project core plan supplies the role for index 2.

## Module interface

Imports: [`electrical.types`](../electrical/types.md).

Exports: `Material`, `Installation`, `CableFamily`, `CableSpec`, `CableUse`, `Cable`, `WireSpec`, `Wire`, `Core`, `Connection`, `CoreColor`, `CoreUse`, `CableReference`.

## `Material`

The two enum values classify the conductor metal. The same cross-sectional area may occur in multiple product families. The family or wire specification retains its material.

```lisp
(type Material copper aluminium)
```

## `Installation`

Installation describes how a run is placed. The project compares this value together with the complete cable specification against its list of permitted combinations. Concealed and exposed distinguish the two run conditions in the example. Panel is available to describe internal wiring. Only methods listed in a supplied use record can pass the installation check.

```lisp
(type Installation concealed exposed panel)
```

## `CableFamily`

`:name` is the family designation. `:material` is the metal used for its conductors. A family may be referenced by several sizes without repeating its name and material.

```lisp
(type CableFamily (:name String :material Material))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Product family name |
| `:material` | `Material` | Conductor material |

## `CableSpec`

`:family` chooses the product family. `:cores` counts all cores in a cable, including those assigned to N and PE. `:area_mm2` is the area of one core in square millimetres. Two installed runs may reference this same catalog value.

```lisp
(type CableSpec (:family CableFamily :cores Integer :area_mm2 Float))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:family` | `CableFamily` | Family record |
| `:cores` | `Integer` | Number of cores |
| `:area_mm2` | `Float` | Area of each core in mm² |

## `CableUse`

`:spec` and `:installation` form a single allowed combination of specification and installation method. The validator must find both on the same row. Looking up the two fields independently would accept combinations absent from the policy.

```lisp
(type CableUse (:spec CableSpec :installation Installation))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:spec` | `CableSpec` | Allowed specification |
| `:installation` | `Installation` | Matching installation method |

## `Cable`

`:id` identifies one physical run. `:spec` supplies its core count, family and cross-section. `:installation` is the actual installation method selected for this run. The ID joins termination rows to a single pair of printed marks.

```lisp
(type Cable (:id String :spec CableSpec :installation Installation))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed cable ID |
| `:spec` | `CableSpec` | Selected cable specification |
| `:installation` | `Installation` | Actual installation method |

## `WireSpec`

`:name` identifies a panel-wire product and `:material` records its metal. The project compares this record with the requested wire specification. The cut wire's size is stored separately.

```lisp
(type WireSpec (:name String :material Material))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:name` | `String` | Panel wire designation |
| `:material` | `Material` | Wire material |

## `Wire`

`:id` is the jumper ID, `:spec` its wire product and `:area_mm2` its cross-section in square millimetres. Each jumper has one logical conductor, addressed by index one in the connection table.

```lisp
(type Wire (:id String :spec WireSpec :area_mm2 Float))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:id` | `String` | Installed wire ID |
| `:spec` | `WireSpec` | Selected wire specification |
| `:area_mm2` | `Float` | Wire area in mm² |

## `Core`

`:cable` references the installed cable and `:index` identifies a physical core within it, starting at one. Core numbers restart for each cable. The role and color come from the project's core assignment.

```lisp
(type Core (:cable Cable :index Integer))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:cable` | `Cable` | Cable instance |
| `:index` | `Integer` | One-based core number |

## `Connection`

`:conductor` stores the cable or wire ID. `:index` is the core number, or one for a single wire. Together these identify the row to check. :a and :b are the supplied endpoints. Their order is retained for display and ignored when checking continuity.

```lisp
(type Connection (:conductor String :index Integer :a Terminal :b Terminal))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:conductor` | `String` | Physical conductor ID |
| `:index` | `Integer` | Core number or one for a wire |
| `:a` | `Terminal` | First terminal |
| `:b` | `Terminal` | Second terminal |

## `CoreColor`

Color vocabulary for the three example cores. A color is catalog metadata. The connection check follows the assigned conductor role and index. The example assigns brown to L, blue to N and the two-color token to PE. These spellings are metadata in the project plan. Swapping them alone leaves the structural endpoint comparison unchanged.

```lisp
(type CoreColor brown blue yellow_green)
```

## `CoreUse`

`:index` selects a core, `:role` assigns its circuit function and `:color` records its color. A project can describe its core plan independently of the physical cable record. Validation builds one expected link per plan row.

```lisp
(type CoreUse (:index Integer :role Role :color CoreColor))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:index` | `Integer` | Core number in the plan |
| `:role` | `Role` | Electrical role |
| `:color` | `CoreColor` | Documented core color |

## `CableReference`

`:area_mm2` is area per core in square millimetres. `:open_min_a` and `:open_max_a` delimit the exposed-current range in amperes. `:hidden_min_a` and `:hidden_max_a` give the concealed range in amperes. `:min_kw` and `:max_kw` record approximate power bounds in kilowatts. This reference table is separate from the list of cable combinations accepted by the project.

```lisp
(type CableReference (:area_mm2 Float :open_min_a Integer :open_max_a Integer
    :hidden_min_a Integer :hidden_max_a Integer :min_kw Float :max_kw Float))
```

| Field | Type | Meaning |
| --- | --- | --- |
| `:area_mm2` | `Float` | Conductor area in mm² |
| `:open_min_a` | `Integer` | Open installation lower current bound in A |
| `:open_max_a` | `Integer` | Open installation upper current bound in A |
| `:hidden_min_a` | `Integer` | Concealed installation lower current bound in A |
| `:hidden_max_a` | `Integer` | Concealed installation upper current bound in A |
| `:min_kw` | `Float` | Lower power reference in kW |
| `:max_kw` | `Float` | Upper power reference in kW |

## Imported by

- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.connections`](../lighting/connections.md)
- [`lighting.project`](../lighting/project.md)
- [`lighting.types`](../lighting/types.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)
- [`wiring.catalog`](catalog.md)
- [`wiring.connections`](connections.md)

---

[↑ wiring](README.md)
