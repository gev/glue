# The default entry point

[Studio](README.md) / `main`

Studio starts here. The project supplies a branch, a connection schedule and a marking policy. The rules turn those inputs into one value for the CLI.

Pass both branches in the same list to detect a shared channel. Validating each branch in a separate run would miss the conflict.

## Module interface

Imports: [`lighting.project`](lighting/project.md), [`lighting.rules`](lighting/rules.md).

Exports: `main`.

```lisp
(module main
    (export main)
    (import lighting.project)
    (import lighting.rules)


    (def main (report (# branch) connections marking)))
```

## `main`

Evaluate the example once and export its structured report. The list around branch is significant: adding another branch here enables project-wide channel, ID and sleeve checks. Supply the corresponding complete list of connections as the second argument. The CLI renders violations, missing fields, labels and connections from this value.

---

[↑ Studio](README.md)
