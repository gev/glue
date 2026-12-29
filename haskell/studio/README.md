# Studio — lighting circuit validation

From the Glue repository root:

```sh
cabal run studio:exe:studio
cabal test studio:test:lighting-validation
cabal run studio:exe:studio -- main.glue
```

Studio uses the Prolog binding from the logic package and the structural
type constructors from the types package. The lighting example lives in
the `glue/lighting` directory.

The default entry point is [main.glue](glue/main.glue). Run `cabal run studio`
to see validation findings, the full connection table, released marks and six
questions with answers computed from the current project. Edit the list of
queries in [main](glue/main.md) to choose which examples appear.

## Inspect the project

Run `cabal run studio -- connections` to print every submitted row, including
duplicates and rows from a project with validation findings. The number after
the slash identifies a core within a run. A jumper uses index 1.

| Command after `cabal run studio --` | Question |
| --- | --- |
| `relay A1` | Which loads are assigned to the module and on which channels? |
| `breaker QF1` | Which lighting groups share this breaker? |
| `load L1` | Which relay channel and breaker are assigned to the group? |
| `wire C1` | Where does each core terminate? |
| `trace W1` | Which further terminals are reachable through possible relay contacts? |

[Project queries](glue/query.md) use the same tables as validation. The first
three commands read branch assignments. The last two read recorded endpoints.
Deleting a phase core leaves the load assignment visible and breaks its path.

## Glue modules

Each file contains one module. Its name is the path relative to the module
root, without the .glue extension. For example, lighting/project.glue declares
lighting.project. A file named demo.glue can declare a simple symbol:

```lisp
(module demo
    (export main)
    (import lighting.project)
    (import lighting.rules)

    (def main (report (# branch) connections marking)))
```

Cabal sets the package data directory to `haskell/studio/glue`. Studio resolves
relative entry paths and filesystem imports against this single directory,
independently of the current working directory. For example, an import of
`lighting.catalog` resolves to `glue/lighting/catalog.glue`. An absolute path
can select an external entry file. Its imports still use the same package root.

The filesystem loader follows top-level imports, checks file names and
rejects cycles. The registry contains Glue source modules. Each module starts
with the same root environment of Haskell bindings, including Prolog, types,
arithmetic, list functions and decimal. Use `import` for dependencies on other
Glue files. An entry exports `main`.

## Packages

Module names follow paths under [glue](glue). The shared packages can be
imported independently of the lighting example.

| Package | Contents |
| --- | --- |
| [electrical](glue/electrical/types.glue) | Supply, conductor roles, buses, ports and terminals |
| [automation](glue/automation) | Relay models, channels, device catalog and switching checks |
| [protection](glue/protection) | Circuit breakers, catalog ratings and checks against a supplied requirement |
| [wiring](glue/wiring) | Cables, wires, cores, installation data and endpoint checks |
| [marking](glue/marking) | Identifier format, sleeve labels and uniqueness checks |
| [validation](glue/validation) | Violations, missing data and the shared requirement helper |
| [common.records](glue/common/records.glue) | Iteration and filtering over records with enum fields |

## Lighting

[Types](glue/lighting/types.glue) composes one aggregate load and its branch
from the shared types. [Catalog](glue/lighting/catalog.glue) specifies the
project supply, breaker requirement, jumper spec, core roles and permitted
cable installations. These choices are inputs to the shared checks.

[Connections](glue/lighting/connections.glue) resolves the Prolog relation
`route` for the lighting circuit and checks the actual links. [Marking](glue/lighting/marking.glue)
assigns device prefixes and builds label pairs. [Rules](glue/lighting/rules.glue)
combines the findings into one report.

[Project](glue/lighting/project.glue) declares the branches and their connections.
[Tests](glue/tests/lighting/tests.glue) checks ordered findings for 31 scenarios.
[Report cases](glue/tests/lighting/report_cases.glue) supplies independent inputs for
the CLI rendering tests. These two test modules are leaves in the import graph.

## Project labels

The load uses L, the automation module A and the breaker QF followed by
a positive integer. An ID is stable across branches: shared modules and
breakers must agree on their definitions. Each load owns a separate channel.
The drawing uses A1; the R1 spelling in the alternative text example is
treated as a legacy label.

Edit the marking declaration in the project to select a scheme:

```lisp
(def marking (Marking :mode endpoints :first 1))
```

The phase path identifies the cable as L1-A1.1. The jumper is A1.1-QF1.
Both ends carry the same text. C1 and W1 are internal conductor keys.
To number all runs starting at 45, use this declaration instead:

```lisp
(def marking (Marking :mode sequential :first 45))
```

Branches consume numbers in project order, cable first and jumper second.
Reordering branches changes sequential labels. Validation suppresses label
output on violations. A shared breaker produces one missing-data entry.

## Scope of the example

The drawing and connection tables define the terminal labels. Port 220
has L, N and PE. The relay has 12 contact pairs plus 24 V DC and RS-485
port descriptions. The project only models the load circuit. The cable
color assignments refer to the three example cores. The panel wire size
is an example input. The table of current ranges is reference data only.

The project specifies one pole, 10 A and curve C. The separate 6 A card
is a mismatch fixture. QF1 lacks a specific breaking capacity. The series
options do not resolve it. The model checks selected catalog properties
and topology. Load current calculations, protection coordination and
installation standards remain outside this example.
