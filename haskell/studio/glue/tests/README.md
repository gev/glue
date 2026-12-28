# Studio tests

[Lighting tests](lighting/README.md) check both the structured findings and
the CLI output. Test modules import the application. The normal entry point
[main](../main.md) has no dependency on the fixtures.

## Run the suite

From the Glue repository root:

```sh
cabal test studio:test:lighting-validation --test-show-details=direct
```

The test driver in `haskell/studio/test/Main.hs` first loads independent input
records for the renderer. It then evaluates the rule tests. Successful output
checks and an empty failure list yield a successful process exit.

## Adding a scenario

For a domain change, specify an input modification and its full ordered list
of findings in the validation suite. For a CLI change, add an independent
report case and describe how the input should appear in the rendered output.
Keep test-only helpers in this package so they stay outside the production
import graph.

---

[↑ Studio](../README.md)
