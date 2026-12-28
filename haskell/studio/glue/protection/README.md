# Protection · Circuit breakers

Keep the project requirement, selected product and model-specific breaking
capacity separate. A model can satisfy the project requirement while still
lacking a catalog value.

| Module | Responsibility |
| --- | --- |
| [protection.types](types.md) | Poles, trip curve, ports, models, ratings and installed breakers |
| [protection.catalog](catalog.md) | Series, device cards and recorded capacities |
| [protection.rules](rules.md) | Comparison with the requirement and lookup by model |

## Two independent checks

The example requests 10 A. The generic C10 model matches the current, pole
count and trip curve. Its breaking capacity in kA is unknown, so the report
lists a missing field.

The C6 fixture has a known breaking capacity. Replacing the selected model
while retaining the 10 A requirement produces a rated-current mismatch.
The catalog checks the full model record before using a rating.

[Lighting requirements](../lighting/catalog.md) · [Project report](../lighting/rules.md)

---

[↑ Studio](../README.md)
