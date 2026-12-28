# Cable and wire catalog

[Studio](../README.md) / [wiring](README.md) / `wiring.catalog`

Families, exact sizes, panel wire and reference ranges are separate catalog entries. The lighting policy determines which combinations are permitted.

To add an alternative product, create a family and a size, then register an allowed installation pair in the project.

## Module interface

Imports: [`wiring.types`](types.md).

Exports: `vvg_ls`, `vvg_frls`, `pvs`, `shvvp`, `sip_4`, `nym`, `vvg_3x15`, `nym_3x15`, `pugv`, `cable_reference`.

## `vvg_ls`

Copper family used as the basis of the first three-core example. The family record carries a designation and metal only; geometry is supplied by the specification below.

```lisp
(def vvg_ls (CableFamily :name "VVGng(A)-LS" :material copper))
```

## `vvg_frls`

A second copper family with a distinct designation. A similar name or an identical cross-section cannot substitute for an exact match of the selected cable specification.

```lisp
(def vvg_frls (CableFamily :name "VVGng(A)-FRLS" :material copper))
```

## `pvs`

A copper flexible cable entry from the family list. No installation combination in the sample policy refers to this family.

```lisp
(def pvs (CableFamily :name "PVS" :material copper))
```

## `shvvp`

A separate copper cord family. It can be referenced by a new specification without changing the constructors or the existing installation policy.

```lisp
(def shvvp (CableFamily :name "ShVVP" :material copper))
```

## `sip_4`

The aluminium example ensures the catalog can represent another material. The family name alone does not determine the number of cores in a CableSpec.

```lisp
(def sip_4 (CableFamily :name "SIP-4" :material aluminium))
```

## `nym`

The alternative copper family behind the second accepted cable. The two example families are distinct even though both project specifications have the same dimensions.

```lisp
(def nym (CableFamily :name "NYM" :material copper))
```

## `vvg_3x15`

The first concrete size used by the lighting project. The area is measured per core in square millimetres. An installed cable adds an ID and installation method to this shared value.

```lisp
(def vvg_3x15 (CableSpec :family vvg_ls :cores 3 :area_mm2 1.5))
```

## `nym_3x15`

An alternative with the same core count and area but a different family. The two-group test uses it to exercise the second permitted installation row.

```lisp
(def nym_3x15 (CableSpec :family nym :cores 3 :area_mm2 1.5))
```

## `pugv`

The panel wire specification chosen for the jumper. Each cut length stores its own ID and area. The current rule compares the wire specification, leaving area as project input.

```lisp
(def pugv (WireSpec :name "PuGV" :material copper))
```

## `cable_reference`

Reference table indexed by conductor area in square millimetres. Each row preserves the source ranges for both installation methods in A and approximate power in kW. The validator uses explicit permitted cable uses and does not interpolate these rows or select a protective device from them.

```lisp
(def cable_reference (#
    (CableReference :area_mm2 1.5 :open_min_a 21 :open_max_a 23
        :hidden_min_a 15 :hidden_max_a 19 :min_kw 3.3 :max_kw 4.1)
    (CableReference :area_mm2 2.5 :open_min_a 27 :open_max_a 30
        :hidden_min_a 21 :hidden_max_a 27 :min_kw 4.6 :max_kw 5.9)
    (CableReference :area_mm2 4.0 :open_min_a 36 :open_max_a 41
        :hidden_min_a 27 :hidden_max_a 38 :min_kw 5.9 :max_kw 8.3)
    (CableReference :area_mm2 6.0 :open_min_a 46 :open_max_a 50
        :hidden_min_a 34 :hidden_max_a 46 :min_kw 7.4 :max_kw 10.1)
    (CableReference :area_mm2 10.0 :open_min_a 63 :open_max_a 80
        :hidden_min_a 50 :hidden_max_a 70 :min_kw 11.0 :max_kw 15.4)))
```

## Imported by

- [`lighting.catalog`](../lighting/catalog.md)
- [`lighting.project`](../lighting/project.md)
- [`tests.lighting.report_cases`](../tests/lighting/report_cases.md)
- [`tests.lighting.tests`](../tests/lighting/tests.md)

---

[↑ wiring](README.md)
