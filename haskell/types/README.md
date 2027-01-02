# Glue types

The Haskell package `types` provides `Glue.Lib.Types` and the schema API
in `Glue.Lib.Types.Value`. Add `glue` and `types` to the consuming component's
`build-depends`. The interpreter in `glue` can run without this library.

```haskell
import Glue.Lib.Builtin (builtin)
import Glue.Lib.Types (types)
import Glue.Module (envFromModules)

-- Pass this environment to runEvalSimple.
env = envFromModules [builtin, types]
```

[The catalog](catalog.glue) uses the same types as SQL and the Einstein
examples. Quote enumeration symbols and pass a record to `construct`.

```lisp
(do
    (type Color 'red 'blue)
    (type House (:position Integer :color Color))
    (def house (construct House (:position 1 :color 'red)))
    (list (describe Color) (describe House) (valid? House house)))
```

The result is `((red blue) (:color Color :position Integer) true)`.
For declared records, `describe` shows field expressions as written.
Validation uses the resolved field schemas captured at declaration time.

## Migration

* Existing imports of `Glue.Lib.Types` keep their names. The providing
  package changed from `glue` to `types`.
* Replace the earlier `Types.Glue.Lib.Types` import with `Glue.Lib.Types`.
  The native module name is `types`.
* Change `(type Color red blue)` to `(type Color 'red 'blue)` and
  `(House :color red)` to `(construct House (:color 'red))`.

Run the library and catalog tests with `cabal test types-glue` from the
repository root. The search example and its integration suite also use
`logic`. Run them with `cabal run einstein-types` and
`cabal test einstein-engines`.
