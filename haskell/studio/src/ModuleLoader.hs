-- | Filesystem adapter for Studio. Parsing, module registration and evaluation use the Glue
-- library. This adapter enforces the project path convention and tracks dependencies while
-- walking the source tree.
module ModuleLoader (loadFromDirectory) where

import Control.Monad (foldM, unless, when)
import Data.List (isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval)
import Glue.IR (IR (List, Symbol))
import Glue.Module (RegisteredModule (..))
import Glue.Module.Loader (loadModuleFile)
import Glue.Module.Registration (buildRegistry, extractModuleName)
import Glue.Module.Registry (ModuleRegistry, emptyRegistry, lookupModule)
import System.FilePath (isAbsolute, isPathSeparator, joinPath, normalise, splitDirectories, (</>), (<.>))

-- | Translate one logical name into a relative source path. A single symbol produces one file at
-- the root. A dotted symbol contributes one directory per leading component and a file for the
-- last component. Reject empty parts and embedded path separators before constructing the path.
modulePath :: Text -> IO FilePath
modulePath key = do
    -- Validate the dotted name before translating it to filesystem components. Reject
    -- consecutive dots as well as empty leading or trailing components.
    let parts = T.splitOn "." key
    when (any (\part -> T.null part || T.any isPathSeparator part) parts) $
        fail ("Invalid module name: " ++ T.unpack key)
    pure (joinPath (map T.unpack parts) <.> "glue")

-- | Read one file with Glue’s parser and compiler. Register the compiled form in a fresh registry
-- to retain imports, rules and other executable forms in the module body. Preserve the file
-- name on registration errors so invalid declarations can be located.
readModule :: FilePath -> IO (RegisteredModule Eval)
readModule file = do
    source <- loadModuleFile file >>= either fail pure
    -- Building a singleton registry uses the same export-list handling as multi-file
    -- registration. The traversal below merges validated modules by name.
    modules <- either (\err -> fail (file ++ ": " ++ show err)) pure (buildRegistry [source])
    case Map.elems modules of
        [unit] -> pure unit
        _ -> fail ("Expected one module in " ++ file)

-- | Return the declared entry name and the registry reachable from it. The root is fixed by the
-- caller. A relative entry must match its entire declared module path. For an absolute entry,
-- the path must end in that sequence of components. Imported files are always resolved under
-- root. The traversal follows top-level import forms and rejects circular imports before
-- evaluation.
loadFromDirectory :: FilePath -> FilePath -> IO (Text, ModuleRegistry Eval)
loadFromDirectory root entry = do
    -- Normalize redundant separators in the entry argument before comparing paths.
    let path = normalise entry
    unit <- readModule (root </> path)
    let key = name unit
    expected <- modulePath key
    -- Compare whole path components. A filename that merely ends with the same characters as
    -- another module name must not count as a match.
    let matches = if isAbsolute path
            then splitDirectories expected `isSuffixOf` splitDirectories path
            else path == expected
    unless matches $ fail (path ++ ": module " ++ T.unpack key ++ " requires " ++ expected)
    -- Start with no active ancestors and no source modules. Native names are already in the
    -- root environment.
    registry <- visit [] emptyRegistry unit
    pure (key, registry)
  where
    -- The parent chain records active ancestors. The registry also holds completed siblings, so
    -- sharing a dependency across two paths is legal.
    visit parents loaded unit = do
        -- Inspect direct forms in the registered body. Quoted examples or nested expressions do
        -- not declare filesystem dependencies.
        let imports = [arg | List [Symbol "import", arg] <- body unit]
            -- Keep the most recent importer first, then reverse the chain for a human-readable
            -- cycle message.
            chain = name unit : parents
        -- Start each dependency with the registry returned by the preceding import. This avoids
        -- rereading shared files and keeps the declared order.
        foldM (resolve chain) (Map.insert (name unit) unit loaded) imports

    -- Resolve both simple and dotted imports using the library name decoder. An active ancestor
    -- is a cycle even though its registry entry already exists.
    resolve chain loaded arg = do
        key <- either (fail . show) pure (extractModuleName arg)
        when (key `elem` chain) $
            fail ("Circular import: " ++ T.unpack (T.intercalate " -> " (reverse (key : chain))))
        -- A previously visited sibling has completed its own dependency walk. For a new name,
        -- verify the declaration at the resolved path before descending.
        case lookupModule key loaded of
            Just _ -> pure loaded
            Nothing -> do
                path <- (root </>) <$> modulePath key
                -- Check the child declaration before registering it under the requested name. A
                -- misplaced file must not introduce an alias.
                child <- readModule path
                unless (name child == key) $
                    fail (path ++ ": expected module " ++ T.unpack key ++ ", found " ++ T.unpack (name child))
                visit chain loaded child
