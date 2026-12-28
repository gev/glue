# Validation scenarios

[Studio](../../README.md) / [tests](../README.md) / [lighting](README.md) / `tests.lighting.tests`

Each case changes one part of the project or combines several failures. It compares the complete ordered result, including subject, rule code and detail.

Run cabal test studio:test:lighting-validation from the repository root. The host checks both these findings and the independently built renderer fixtures.

## Module interface

Imports: [`automation.types`](../../automation/types.md), [`automation.catalog`](../../automation/catalog.md), [`common.records`](../../common/records.md), [`marking.types`](../../marking/types.md), [`marking.rules`](../../marking/rules.md), [`protection.types`](../../protection/types.md), [`protection.catalog`](../../protection/catalog.md), [`protection.rules`](../../protection/rules.md), [`validation.types`](../../validation/types.md), [`wiring.types`](../../wiring/types.md), [`wiring.catalog`](../../wiring/catalog.md), [`wiring.connections`](../../wiring/connections.md), [`lighting.types`](../../lighting/types.md), [`lighting.catalog`](../../lighting/catalog.md), [`lighting.rules`](../../lighting/rules.md), [`lighting.marking`](../../lighting/marking.md), [`lighting.project`](../../lighting/project.md).

Exports: `main`.

Private definitions: `expect`, `issue`, `with_breaker`, `without_pe`, `swap_neutral`, `reverse_link`, `second_path`, `second_links`, `two_groups`, `numeric`, `second`, `wrong_terminal`, `wrong_pugv`, `other_path`, `alternate_breaker`, `alternate_relay`, `legacy_load`, `shared_report`, `invalid_report`, `numeric_report`.

## `expect`

Compare actual and expected by structural equality. A match contributes no rows. A mismatch retains the case label and both full values for diagnosis. Comparing the complete value catches additional findings, omissions, duplicate rows and changes in order.

```lisp
(def (expect label actual expected)
    (if (eq actual expected) (range 0)
        (# (:case label :expected expected :actual actual))))
```

## `issue`

Create an expected violation directly from its three fields. This helper bypasses the production predicate and supplies literal rule and detail codes for the expected list.

```lisp
(def (issue subject rule detail)
    (Violation :subject subject :rule rule :detail detail))
```

## `with_breaker`

Copy the reference branch with one replacement breaker model. Preserve the device ID and requested current, so changing the catalog selection cannot silently change the design requirement being tested.

```lisp
(def (with_breaker model)
    (Branch :load living_room :channel channel :cable cable :jumper jumper
        :neutral neutral :earth earth
        :breaker (CircuitBreaker :id "QF1" :model model :required_current_a 10)))
```

## `without_pe`

Predicate for removing the third core. It selects by index alone because the fixture contains a single multicore cable plus a one-conductor jumper. The return value is true for every retained connection.

```lisp
(def (without_pe item)
    (not (eq item.index 3)))
```

## `swap_neutral`

Rebuild the second core with the correct neutral terminal at the load and an earth tap at the panel. Keeping the core key stable ensures the endpoint check sees an existing row rather than a missing core.

```lisp
(def (swap_neutral item)
    (if (eq item.index 2)
        (connect (Core :cable cable :index 2)
            (pin "L1" 'supply 220 'N) (pin "PE1" 'distribution 1 'tap))
        item))
```

## `reverse_link`

Exchange the two ends of one connection and retain the conductor and core number. Applying this to every row tests undirected equality independently of the order of the rows themselves.

```lisp
(def (reverse_link item)
    (Connection :conductor item.conductor :index item.index :a item.b :b item.a))
```

## `second_path`

Create a second aggregate load with its own cable and jumper. Share the relay, breaker and buses with the reference branch. The supplied index is the only allocation variable, so valid, occupied and out-of-range cases can reuse the same topology.

```lisp
(def (second_path index)
    (Branch :load (LightingGroup :id "L2" :supply mains :rated_power_w 70.0)
        :channel (RelayChannel :module relay :index index)
        :breaker breaker :neutral neutral :earth earth
        :cable (Cable :id "C2" :spec nym_3x15 :installation concealed)
        :jumper (Wire :id "W2" :spec pugv :area_mm2 1.5)))
```

## `second_links`

Append the second branch's four observed links to the original table. Both relay endpoints use its selected channel. The bus and breaker references deliberately remain common. This keeps the fixture consistent even when exercising an invalid channel number.

```lisp
(def (second_links path)
    (def index path.channel.index)
    (concat connections (#
        (connect (Core :cable path.cable :index 1) (pin "L2" 'supply 220 'L) (pin "A1" 'contact index 'input))
        (connect (Core :cable path.cable :index 2) (pin "L2" 'supply 220 'N) (pin "N1" 'distribution 1 'tap))
        (connect (Core :cable path.cable :index 3) (pin "L2" 'supply 220 'PE) (pin "PE1" 'distribution 1 'tap))
        (wire_link path.jumper (pin "A1" 'contact index 'output) (pin "QF1" 'outgoing 1 'terminal_2)))))
```

## `two_groups`

Build the second branch and its matching connection table together. Return just the ordered validation findings, allowing channel bounds and occupancy to be tested without involving sleeve generation.

```lisp
(def (two_groups index)
    (def second (second_path index))
    (validate (# branch second) (second_links second)))
```

## `numeric`

A sequential policy with an initial number well above one. The two-group case checks that the first number is respected and that the second pair continues the same sequence.

```lisp
(def numeric (Marking :mode sequential :first 45))
```

## `second`

The standard second line uses another channel on the same relay. Other fixtures reuse its physical runs to change a single project property without redefining every conductor.

```lisp
(def second (second_path 2))
```

## `wrong_terminal`

Replace the jumper's selected breaker contact with the opposite terminal name. The breaker device, conductor and port index still match, isolating the terminal-name check.

```lisp
(def (wrong_terminal item)
    (if (eq item.conductor "W1")
        (wire_link jumper (pin "A1" 'contact 1 'output) (pin "QF1" 'outgoing 1 'terminal_1))
        item))
```

## `wrong_pugv`

Substitute an arbitrary wire specification on a jumper that keeps its ID and size. The connection rows can be reused because they refer to the run by ID. This isolates product selection from endpoint comparison.

```lisp
(def (wrong_pugv wire_spec)
    (Branch :load living_room :channel channel :cable cable
        :jumper (Wire :id "W1" :spec wire_spec :area_mm2 1.5)
        :neutral neutral :earth earth :breaker breaker))
```

## `other_path`

Construct a second assignment while varying the load tag, automation module or circuit breaker. Use the same cable and jumper as the second branch. Identity tests can now distinguish a duplicate load from conflicting descriptions of shared devices.

```lisp
(def (other_path name unit protection)
    (Branch :load (LightingGroup :id name :supply mains :rated_power_w 70.0)
        :channel (RelayChannel :module unit :index 2) :breaker protection :neutral neutral :earth earth
        :cable second.cable :jumper second.jumper))
```

## `alternate_breaker`

Reuse the original breaker tag with the known lower-current model. Its capacity is present in the catalog. This fixture can trigger an identity conflict independently of a missing catalog field.

```lisp
(def alternate_breaker (CircuitBreaker :id "QF1" :model nb1_c6 :required_current_a 10))
```

## `alternate_relay`

Give the existing automation tag a different model definition. The selected second channel is within both models' ranges, so the conflict is about inconsistent device identity rather than an invalid channel.

```lisp
(def alternate_relay (RelayModule :id "A1" :model
    (RelayModel :name "Test relay" :channels 2 :power relay_power :power_supply relay_12.power_supply
        :control relay_control :contact relay_contact :switches_ac true :switches_dc false
        :min_voltage_v 24 :max_voltage_v 230 :max_current_a 15)))
```

## `legacy_load`

The old group prefix contains a letter after the currently required prefix. The rest of the devices keep their original definitions. Only the invalid load identifier should be reported.

```lisp
(def legacy_load (other_path "LG2" relay breaker))
```

## `shared_report`

Two valid branches use separate relay channels and share a single breaker. The catalog query should produce one finding for the shared device even though the report processes two lines.

```lisp
(def shared_report (report (# branch second) (second_links second) numeric))
```

## `invalid_report`

Keep the three cable cores and omit the jumper. This report must suppress the entire set of sleeve labels when one required connection is absent.

```lisp
(def invalid_report (report (# branch) (take 3 connections) marking))
```

## `numeric_report`

Use a correct topology with a sequential policy starting at zero. The only violation should identify the project-level initial number. Endpoint mode would ignore the same field.

```lisp
(def numeric_report (report (# branch) connections (Marking :mode sequential :first 0)))
```

## `main`

Collect all failing cases into a flat list. An empty list is the success value consumed by the Cabal test runner. Each scenario below names a deliberate change to the input and states its full expected outcome.

### 1. One rating per shared breaker

The same device protects both lines. Its absent rating must appear once even though both lines visit the breaker.

```lisp
(expect "one rating per shared breaker" shared_report.missing
    (# (MissingData :subject "QF1" :field 'breaking_capacity_ka)))
```

### 2. Conflicting breaker definitions

Keep the protection ID and substitute a different model. Shared use is legal only for matching records.

```lisp
(expect "conflicting breaker" (check_ids (# branch (other_path "L2" relay alternate_breaker)) branch)
    (# (issue "QF1" 'conflicting_id 'breaker)))
```

### 3. Conflicting relay models

Keep the automation identifier while changing the model. The expected subject is the installed module and not the channel.

```lisp
(expect "conflicting automation module" (check_ids (# branch (other_path "L2" alternate_relay breaker)) branch)
    (# (issue "A1" 'conflicting_id 'automation)))
```

### 4. Suppress labels after a violation

Remove the panel link. A report containing a violation must return an empty list of printable labels.

```lisp
(expect "invalid project suppresses labels" invalid_report.labels (range 0))
```

### 5. Invalid sequence start

Start sequential numbering at zero. The project owns this failure because the policy is shared across the whole run.

```lisp
(expect "invalid sequence start" numeric_report.violations
    (# (issue "project" 'invalid_number 'first)))
```

### 6. Automation prefix

Use the legacy relay prefix against the automation convention. A valid number cannot compensate for a wrong prefix.

```lisp
(expect "automation prefix" (valid_id "R1" "A") false)
```

### 7. Invalid suffix

Append a letter after a valid load ordinal. Every character in the suffix must be a digit.

```lisp
(expect "invalid suffix" (valid_id "L1a" "L") false)
```

### 8. Endpoint labels

Build the two endpoint strings explicitly, including the channel separator. Check both ends of each run and the conductor IDs in cable-first order.

```lisp
(expect "endpoint labels" (labels (# branch) (Marking :mode endpoints :first 1))
    (# (Label :conductor "C1" :start "L1-A1.1" :end "L1-A1.1")
       (Label :conductor "W1" :start "A1.1-QF1" :end "A1.1-QF1")))
```

### 9. One sequence across branches

Number two branches together. The jumper consumes the next number after its cable. The following branch continues the sequence rather than restarting it.

```lisp
(expect "shared sequence" (labels (# branch second) numeric)
    (# (label "C1" "45") (label "W1" "46") (label "C2" "47") (label "W2" "48")))
```

### 10. Different text at the two ends

Supply different texts for one physical run. Its start is unique, so only the end comparison should fail.

```lisp
(expect "wrong marking on one end" (check_labels (#
    (Label :conductor "C1" :start "45" :end "46")))
    (# (issue "C1" 'label_mismatch 'ends)))
```

### 11. Duplicate sleeve text

Give two runs the same text on both ends. Expect a finding for each owner in the original order.

```lisp
(expect "reused label" (check_labels (# (label "C1" "45") (label "W1" "45")))
    (# (issue "C1" 'duplicate_label 'mark) (issue "W1" 'duplicate_label 'mark)))
```

### 12. Legacy lighting prefix

The previous lighting naming convention leaves a letter in the numeric suffix. The module and breaker definitions remain consistent.

```lisp
(expect "old lighting prefix" (check_ids (# branch legacy_load) legacy_load)
    (# (issue "LG2" 'invalid_id 'lighting)))
```

### 13. Duplicate load ID

Assign the same load ID to two branches. Check the first occurrence against the full list and expect its own duplicate finding.

```lisp
(expect "shared load ID" (check_ids (# branch (other_path "L1" relay breaker)) branch)
    (# (issue "L1" 'duplicate_id 'lighting)))
```

### 14. Positive ordinal

A prefix with two letters followed by a multi-digit positive number must pass. This case checks that the suffix starts after the complete prefix.

```lisp
(expect "positive ordinal" (valid_id "QF10" "QF") true)
```

### 15. Zero ordinal

Reject the single zero even though all characters are digits. Positive ordinals begin at one.

```lisp
(expect "zero ordinal" (valid_id "A0" "A") false)
```

### 16. Incorrect jumper terminal

Preserve the jumper key and breaker tag but change the terminal. The validator should report an endpoint error on the wire.

```lisp
(expect "breaker input instead of output" (validate (# branch) (each wrong_terminal connections))
    (# (issue "W1" 'wrong_endpoints 'jumper)))
```

### 17. Wire product mismatch

Replace the panel wire with a different copper product. Equal conductor material alone does not satisfy the product requirement.

```lisp
(expect "panel wire" (validate (# (wrong_pugv (WireSpec :name "Other" :material copper))) connections)
    (# (issue "W1" 'unsupported_wire 'spec)))
```

### 18. Unknown breaking capacity

The generic breaker has no model-specific catalog row. Check the installed subject and symbolic name of the missing field.

```lisp
(expect "missing catalog rating" (missing_data branch.breaker)
    (# (MissingData :subject "QF1" :field 'breaking_capacity_ka)))
```

### 19. Known breaking capacity

The product-card model has a known breaking capacity. This isolated lookup is independent of its mismatch with the example rated current.

```lisp
(expect "known catalog rating" (missing_data alternate_breaker) (range 0))
```

### 20. One lighting group

The untouched single branch is the positive reference for topology. Catalog completeness is checked separately.

```lisp
(expect "one group" (validate (# branch) connections) (range 0))
```

### 21. Reversed endpoints

Reverse every link without changing the two terminal values. The physical connection must still match in each case.

```lisp
(expect "undirected connections" (validate (# branch) (each reverse_link connections)) (range 0))
```

### 22. Shared buses and separate channels

The two assignments reuse the device and buses but occupy distinct channels. Both physical runs are independently owned.

```lisp
(expect "two channels and common buses" (two_groups 2) (range 0))
```

### 23. Occupied relay channel

Use the original channel a second time. Both assignments see two owners and produce one finding each in branch order.

```lisp
(expect "channel already used" (two_groups 1)
    (# (issue "L1" 'channel_in_use 'channel) (issue "L2" 'channel_in_use 'channel)))
```

### 24. Above the channel range

Choose the first number above the model range. Terminal records follow that same number so the only error is the unavailable channel.

```lisp
(expect "channel 13" (two_groups 13) (# (issue "L2" 'unknown_channel 'channel)))
```

### 25. Below the channel range

Channel indices are one-based. Zero is representable as an integer, which lets the rule produce a domain finding.

```lisp
(expect "channel 0" (two_groups 0) (# (issue "L2" 'unknown_channel 'channel)))
```

### 26. Missing protective core

Remove exactly the third core. The conductor ID still exists on other rows, so lookup must include the core index.

```lisp
(expect "missing PE" (validate (# branch) (select without_pe connections))
    (# (issue "C1" 'missing_connection 'PE)))
```

### 27. Neutral connected to the protective bus

The neutral core is present but its far end belongs to the protective bus. This distinguishes wrong endpoints from an absent connection.

```lisp
(expect "neutral on earth bus" (validate (# branch) (each swap_neutral connections))
    (# (issue "C1" 'wrong_endpoints 'N)))
```

### 28. Breaker current mismatch

Select the lower rated breaker while retaining the original current requirement. The curve and pole count still agree.

```lisp
(expect "breaker rating" (validate (# (with_breaker nb1_c6)) connections)
    (# (issue "QF1" 'rated_current_mismatch 'rated_current_a)))
```

### 29. Duplicate core row

Append an identical copy of the first row. The count check must reject duplicate definitions even when both endpoint pairs match.

```lisp
(expect "duplicate core" (validate (# branch) (append connections (head connections)))
    (# (issue "C1" 'duplicate_connection 'L)))
```

### 30. Missing jumper

Retain all three cable cores and drop the final jumper. A complete cable must not hide a missing wire.

```lisp
(expect "missing jumper" (validate (# branch) (take 3 connections))
    (# (issue "W1" 'missing_connection 'jumper)))
```

### 31. Multiple simultaneous failures

Combine a current mismatch with the loss of two links. The result must preserve all three findings in equipment, core and jumper order.

```lisp
(expect "multiple problems" (validate (# (with_breaker nb1_c6)) (take 2 connections))
    (# (issue "QF1" 'rated_current_mismatch 'rated_current_a)
       (issue "C1" 'missing_connection 'PE)
       (issue "W1" 'missing_connection 'jumper)))
```

---

[↑ tests.lighting](README.md)
