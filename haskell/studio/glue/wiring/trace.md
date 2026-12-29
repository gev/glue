# Terminal traversal

[Wiring](README.md) / `wiring.trace`

`(on_wire connections "C1")` selects all recorded rows for the cable.
Each row identifies its own core. A terminal includes the device, port kind,
port index and contact name. Two cores meeting different contacts of the
same load have distinct endpoints.

```lisp
(trace connections (# (pin "L1" 'supply 220 'N)))
```

Import [wiring.connections](connections.md) for `pin`. The example returns
the starting terminal and the N1 tap. Use [topology](../lighting/queries.md)
as the edge list to include possible passages through relay contacts.

`trace` accepts edges with fields `:a` and `:b` and a list of distinct
starting terminals. It follows each edge in either direction. Each result
contains a `:pin` and a `:path` of steps with the original `:edge` and its
`:target`. Roots have empty paths. Breadth-first traversal keeps the first
shortest path to each terminal and terminates on cycles.
