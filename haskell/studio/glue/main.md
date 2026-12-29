# The default entry point

[Studio](README.md) / `main`

Run `cabal run studio` to validate the [project](lighting/project.md), print
the submitted cores and released marks, and ask six [queries](query.md).
The [rules](lighting/rules.md) check all branches together so shared devices
and duplicate channel assignments are visible across the entire project.

## Module interface

`main.validation` contains the complete report. Its violations determine the
exit status. Submitted connections remain visible when a violation prevents
the release of labels.

`main.questions` preserves the order below. Each call to `ask` stores the
command, the installed tag and the rows returned by the lookup. The CLI
formats the question and its answers in Russian. Use the same tag expression
for any additional example that should follow project renames.

```lisp
(module main
    (export
        main
    )

    (import lighting.project)
    (import lighting.rules)
    (import query)

    (def (ask command lookup tag)
        (
            :command command
            :tag tag
            :answers (lookup tag)
        )
    )

    (def questions
        (#
            (ask 'relay query_relay relay.id)
            (ask 'breaker query_breaker breaker.id)
            (ask 'load query_load living_room.id)
            (ask 'wire query_wire cable.id)
            (ask 'wire query_wire jumper.id)
            (ask 'trace query_trace jumper.id)
        )
    )

    (def main
        (
            :validation (report branches connections marking)
            :questions questions
        )
    )
)
```

[↑ Studio](README.md)
