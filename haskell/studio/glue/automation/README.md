# Automation · Relay channels

A channel belongs to an installed module. The model describes the available
contacts and ratings, while the installation supplies the project ID.

| Module | What to look for |
| --- | --- |
| [automation.types](types.md) | Model, installed unit and channel assignment |
| [automation.catalog](catalog.md) | Relay 12 contact pairs, power supply and control interface |
| [automation.rules](rules.md) | Channel bounds, occupancy, voltage range and current kind |

## Channel ownership

In `A1.1`, the first part identifies the module and the second part selects
its first channel. The validator counts all matching assignments, including
the one being checked. Each group must find exactly one match. Two groups
using the same channel each receive their own finding.

The contact voltage limits apply to the load. The module electronics have
a separate supply. The channel rule checks the appropriate AC or DC flag
and the voltage interval. It does not derive current from load power.

[Project assignment](../lighting/project.md) · [Relay endpoints](../lighting/connections.md)

---

[↑ Studio](../README.md)
