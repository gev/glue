# Identifiers and sleeve labels

[Lighting](../lighting/marking.md) decides which device names go into the
printed text. This package defines the marking formats and checks each batch.

- [marking.types](types.md) defines a policy, its starting number and the text at both ends.
- [marking.rules](rules.md) validates IDs, creates label pairs and checks equality and uniqueness.

## Two policies for the same branch

| Mode | Cable C1 | Jumper W1 |
| --- | --- | --- |
| Endpoints | `L1-A1.1` | `A1.1-QF1` |
| Sequential, starting at 45 | `45` | `46` |

C1 remains the internal key for all three cores. W1 identifies the jumper.
The two ends of a run receive identical text. Reusing the same start text
on two runs produces a finding for each owner.

Device IDs use a prefix and a positive decimal suffix without leading zeros.
For example, QF10 passes the format test, while QF01 fails. Project-wide
identity checks are separate from this format check.

[Project policy](../lighting/project.md) · [Label release conditions](../lighting/rules.md)

---

[↑ Studio](../README.md)
