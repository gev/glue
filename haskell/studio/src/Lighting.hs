-- | Host bindings and entry evaluation for Studio. The filesystem layer supplies a registry and
-- Glue owns the evaluation of each imported module.
module Lighting (runLighting, runQuery, runConnections) where

import Data.Text qualified as T
import Glue.Eval (Eval, eval, getRuntime, putRuntime, runEvalSimple, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (Integer, List, NativeFunc, String, Symbol))
import Glue.Lib.Bool (bool)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.List qualified as Lists
import Glue.Lib.Math.Arithmetic (arithmetic)
import Glue.Lib.Module (moduleModule)
import Glue.Lib.Module.Import (importModule)
import Glue.Module (envFromModules, nativeModule)
import Glue.Runtime (registry)
import Logic.Glue.Lib.Prolog (prolog)
import ModuleLoader (loadFromDirectory)
import Paths_studio (getDataDir)
import Types.Glue.Lib.Types (types)

-- | Expose an integer as decimal text for sleeve numbers and relay channel indices. Keeping the
-- type check here makes accidental use of floats or records a normal Glue argument error.
-- Identifier validation and the choice of numbering mode belong to Glue.
decimal :: IR Eval
decimal = NativeFunc $ \case
    Integer n -> pure (String (T.pack (show n)))
    _ -> throwError (wrongArgumentType ["integer"])

-- | Evaluate the exported main value of one entry file. Relative paths start at the Cabal data
-- root. A fresh runtime per invocation keeps the project, report fixtures and validation suite
-- isolated. The returned IR can be a structured report or a list of findings. Loading and
-- evaluation errors fail the IO action before rendering.
runLighting :: FilePath -> IO (IR Eval)
runLighting entry = runEntry entry (Symbol "main")

-- | Read every submitted row independently of validation and label release.
runConnections :: IO (IR Eval)
runConnections = runEntry "lighting/project.glue" (Symbol "connections")

-- | Pass the tag as a literal string, including punctuation and quotes.
runQuery :: T.Text -> T.Text -> IO (IR Eval)
runQuery command tag = runEntry "query.glue" (List [Symbol ("query_" <> command), String tag])

-- | Evaluate an expression in the entry module's exported environment.
runEntry :: FilePath -> IR Eval -> IO (IR Eval)
runEntry entry expression = do
    -- Cabal exposes the directory containing the module tree, including packaged data files.
    -- Relative imports keep this root even for an external entry.
    root <- getDataDir
    -- The local native module contributes the decimal binding. Every source module inherits
    -- these libraries through its root environment, including those evaluated in isolation.
    let studio = nativeModule "studio" [("decimal", decimal)]
        -- Combine native frames once. The import form and the data constructors are therefore
        -- available before the first source-level import.
        prelude = envFromModules [builtin, moduleModule, bool, Lists.list, arithmetic, prolog, types, studio]
    -- Resolve the reachable source files before evaluating any of their bodies. This also
    -- reports a cycle before the first recursive import can run.
    (key, modules) <- loadFromDirectory root entry
    -- Install only the file registry into the runtime created by Glue. The initial environment,
    -- cache and call stack continue to belong to the evaluator.
    let run = do
            runtime <- getRuntime
            putRuntime runtime{registry = modules}
            -- Import exposes the entry exports in the caller frame. Evaluating the expression after that
            -- step respects the same visibility rules as any other import.
            _ <- importModule (T.splitOn "." key)
            eval expression
    -- The result carries a final runtime as well as a value. The next invocation begins with an
    -- independent cache.
    result <- runEvalSimple run prelude
    either (fail . show) (pure . fst) result
