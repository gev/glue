# Lighting · One circuit from project to report

A lighting group is one independently switched load. Several fixtures in a room
can share an ID and a total power rating. Each branch assigns a relay channel,
a breaker, a cable, a panel wire and two buses to one group.

## Read the example

Start with [lighting.project](project.md). The branch describes the intended
equipment. The four connection rows describe the actual terminations. The
validator derives expected endpoints from the branch and checks the rows
against them.

| Conductor | One end | Other end |
| --- | --- | --- |
| C1, core 1 | Load L1, phase L | A1, channel 1 input |
| C1, core 2 | Load L1, neutral N | N1, bus tap |
| C1, core 3 | Load L1, protective contact PE | PE1, bus tap |
| W1, jumper | A1, channel 1 output | QF1, outgoing terminal 2 |

## Modules in evaluation order

1. [lighting.types](types.md) composes the group and branch from the shared equipment records.
2. [lighting.catalog](catalog.md) sets the supply, breaker requirement, jumper specification, core plan and permitted cable installations.
3. [lighting.project](project.md) instantiates the devices and records the observed links.
4. [lighting.connections](connections.md) queries the Prolog relation `route` for the three core roles. Glue resolves the device IDs and port indices and checks the resulting terminal pairs and link ownership.
5. [lighting.marking](marking.md) verifies project ID conventions and produces two labels per branch.
6. [lighting.rules](rules.md) composes branch and project checks. Use `validate` for topology findings and `report` for the full result.
7. [lighting.queries](queries.md) selects assignments and traces recorded cores through relay contacts.

## Try changing the channel

In a copy of the project, change the assignment from channel 1 to channel 2
and leave the observed links intact. Channel 2 exists, but the phase and the
jumper still point at channel 1. Both links should fail the endpoint check.

[The entry module](../main.md) passes a singleton list to `report`. For two
groups, pass both branches and their combined connection table in one call.
That gives the validator the complete set of assignments and sleeve texts.

[Lighting tests](../tests/lighting/README.md) · [Cable catalog](../wiring/catalog.md) · [Marking rules](../marking/README.md)

---

[↑ Studio](../README.md)
