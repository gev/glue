# Assignments and possible paths

[Lighting](README.md) / `lighting.queries`

`by_relay`, `by_breaker` and `by_load` take a branch list and a device ID.
Each returns full branches in input order. For example, to find the groups
assigned to a shared breaker, import `common.records` and use

```lisp
(each
    (lambda (path)
        path.load.id
    )
    (by_breaker branches "QF1")
)
```

`(topology branches connections)` adds one possible contact edge per
channel of each distinct installed relay module. Contacts use the model's
terminal names. Other internal paths require explicit edges.

`(trace_wire branches connections "W1")` returns the original row in
`:link` and onward [paths](../wiring/trace.md) in `:routes`. The two
endpoints are already present in the link. A closed A1.1 contact lets the
example reach C1/1 and L1. Removing C1/1 stops traversal at the relay input.
A trace describes possible connectivity without tracking switch state.
