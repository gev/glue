# Studio · Lighting validation

Studio checks a lighting circuit against its connection schedule. The example
assigns one lighting group to a relay channel, with a three-core cable to
the load and a jumper between the relay and the circuit breaker.

Run these commands from the Glue repository root:

```sh
cabal run studio:exe:studio
cabal test studio:test:lighting-validation
```

[The entry module](main.md) passes a list of branches, the observed links and
a marking policy to `report`. The default output includes the full connection table and six answered queries. The example has no violations. The catalog lacks
the selected breaker's breaking capacity. Studio lists that gap separately
and still produces labels for the cable and jumper.

See [project queries](query.md) for assignment lookups and terminal traversal.

## Follow one connection

1. Compare the intended branch with the four observed rows in [the project](lighting/project.md).
2. Trace the protective core through the [route relation](lighting/connections.md).
3. See how the [lighting rules](lighting/rules.md) combine equipment and endpoint checks.
4. Compare a missing protective core and a misplaced neutral in [the test cases](tests/lighting/README.md).

## Packages

| Package | Responsibility |
| --- | --- |
| [lighting](lighting/README.md) | Aggregate loads, project policy, topology and reporting |
| [electrical](electrical/README.md) | Supplies, ports, terminals and buses |
| [automation](automation/README.md) | Relay models and channel allocation |
| [protection](protection/README.md) | Breaker selection and catalog completeness |
| [wiring](wiring/README.md) | Cables, jumpers, cores and terminal comparisons |
| [marking](marking/README.md) | Device identifiers and sleeve labels |
| [validation](validation/README.md) | Findings and the shared requirement helper |
| [common](common/README.md) | Iteration and filtering over records |
| [tests](tests/README.md) | Validation scenarios and CLI report fixtures |

## Module layout

This directory is the module root. The name `lighting.project` maps to
`lighting/project.glue`. Each file contains a single module, with its exports
before its imports. Haskell bindings for types, Prolog and built-in functions
are available in the root environment. Import dependencies on other Glue
files explicitly.

The shared packages are independent of lighting. Lighting composes their
types and rules. Tests import the project and its dependencies. The loader
rejects circular imports and mismatches between module names and paths.

[Studio build and model scope](../README.md)
