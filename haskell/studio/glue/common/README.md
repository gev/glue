# Record traversal

[common.records](records.md) provides two operations used in channel
allocation, conductor matching and catalog lookups.

- `each` applies a function to every row in order. It passes indices through
  the list binding to preserve symbol-valued fields such as PE.
- `select` keeps every matching row in input order, including duplicates.

## Why preserve duplicates?

The [link check](../wiring/connections.md) finds rows by conductor ID and
core index. Zero matches indicate a missing connection. One permits a
terminal comparison. Two indicate a duplicate even when both rows match
exactly. Deduplication during filtering would hide that error.

The [relay check](../automation/rules.md) uses the same operation with a
different key, the module ID and channel index.

---

[↑ Studio](../README.md)
