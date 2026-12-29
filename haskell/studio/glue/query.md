# Project queries

[Studio](README.md) / `query`

The command entry binds [lighting.queries](lighting/queries.md) and
[wiring.trace](wiring/trace.md) to [lighting.project](lighting/project.md).
Each exported function takes a string tag and returns a list. A missing tag
returns an empty list. Duplicate assignments and duplicate core rows stay visible.

| CLI arguments | Glue call | Example result |
| --- | --- | --- |
| `relay A1` | `(query_relay "A1")` | L1 on channel 1, protected by QF1 |
| `breaker QF1` | `(query_breaker "QF1")` | L1 via A1.1 |
| `load L1` | `(query_load "L1")` | A1.1 and QF1 |
| `wire C1` | `(query_wire "C1")` | Three rows with both endpoints |
| `trace W1` | `(query_trace "W1")` | One jumper with paths to the relay input and load |

Use `cabal run studio -- connections` for the whole table in project order.
This command reads the exported project value directly. Each row has a
conductor ID, a one-based core index and two terminal addresses.
