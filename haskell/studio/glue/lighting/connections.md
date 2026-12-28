# Deriving expected connections

[Studio](../README.md) / [lighting](README.md) / `lighting.connections`

A four-place Prolog relation maps each role to the terminal vocabulary. Glue then supplies device identities and indices and compares the constructed connections against the observed ones.

Change the neutral core destination from N1 to PE1. The route query still resolves the neutral to N and a distribution tap. Resolving the branch selects N1, which makes the observed endpoint fail the comparison.

## Module interface

Imports: [`common.records`](../common/records.md), [`validation.rules`](../validation/rules.md), [`wiring.types`](../wiring/types.md), [`wiring.connections`](../wiring/connections.md), [`lighting.catalog`](catalog.md).

Exports: `check_connections`, `known_link`.

Private definitions: `route`, `phase_route`, `neutral_route`, `earth_route`.

## `route`

A four-place Prolog relation. The first atom identifies a conductor role. The remaining columns name the load terminal, the opposite port kind and its terminal. The three roles must each resolve to exactly one answer because the endpoint constructor reads the answer as a single record.

```lisp
(rule route
    ((phase L contact input))
    ((neutral_core N distribution tap))
    ((earth_core PE distribution tap)))
```

## `phase_route`

Resolve the switched core once at module evaluation. The result names the load's L terminal and the relay contact input. Device and channel selection are deferred until the rule sees a particular branch.

```lisp
(def phase_route (solve (?name ?kind ?terminal) (route phase ?name ?kind ?terminal)))
```

## `neutral_route`

Look up the N contact and a distribution tap. This route shares its target port kind with the protective conductor. The returned load terminal name selects the neutral bus for the current branch.

```lisp
(def neutral_route (solve (?name ?kind ?terminal) (route neutral_core ?name ?kind ?terminal)))
```

## `earth_route`

Resolve the protective conductor's PE name and tap. It uses the earth bus of this branch. The bus role is checked separately, so a wrong role and an incorrect terminal pair can both be reported.

```lisp
(def earth_route (solve (?name ?kind ?terminal) (route earth_core ?name ?kind ?terminal)))
```

## `check_connections`

For one intended branch, validate the roles of the two buses, expand the catalog's core plan into expected connections, and then check the panel jumper. Search the entire submitted connection list by conductor ID and index. Return findings in bus, core-plan and jumper order. Extra connections are handled in a separate project-wide pass.

```lisp
(def (check_connections links path)
    (def load path.load)
    (def channel path.channel)
    (def model channel.module.model)
    (def breaker path.breaker)
    (def cable path.cable)
    (def (load_link i endpoints)
        (def target (if (eq endpoints.kind 'contact) channel.module.id
            (if (eq endpoints.name 'N) path.neutral.id path.earth.id)))
        (def index (if (eq endpoints.kind 'contact) channel.index 1))
        (connect (Core :cable cable :index i)
            (pin load.id 'supply load.supply.voltage_v endpoints.name)
            (pin target endpoints.kind index endpoints.terminal)))
    (flatten (#
        (require (eq path.neutral.role 'N) path.neutral.id 'wrong_bus 'N)
        (require (eq path.earth.role 'PE) path.earth.id 'wrong_bus 'PE)
        (each (lambda (core)
            (def route_info (if (eq core.role 'L) phase_route
                (if (eq core.role 'N) neutral_route earth_route)))
            (check_link links (load_link core.index route_info) core.role)) lighting_cores)
        (check_link links (wire_link path.jumper
            (pin channel.module.id model.contact.kind channel.index model.contact.second)
            (pin breaker.id breaker.model.outgoing.kind 1 breaker.model.outgoing.terminal)) 'jumper))))
```

## `known_link`

For one submitted row, count how many branches own this conductor and index. A cable owns its declared range of cores; a jumper owns index one. Zero owners means an unknown run or an out-of-range index. More than one owner makes the assignment ambiguous. This is the reverse direction of the expected-link check.

```lisp
(def (known_link branches item)
    (def owners (select (lambda (path)
        (or (and (eq item.conductor path.cable.id)
                 (and (>= item.index 1) (<= item.index path.cable.spec.cores)))
            (and (eq item.conductor path.jumper.id) (eq item.index 1)))) branches))
    (require (eq (length owners) 1) item.conductor 'unknown_or_shared_conductor 'index))
```

## Imported by

- [`lighting.rules`](rules.md)

---

[↑ lighting](README.md)
