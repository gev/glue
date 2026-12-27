-- | Scope term shorthand, then let Glue evaluate ordinary functions and goals.
module Logic.Glue.Lib.Relational.Syntax (withTerms, solveWith) where

import Control.Monad (foldM)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Env qualified as Env
import Glue.Eval (Eval, apply, eval, getEnv, putEnv)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Atom (atom)
import Logic.Glue.Lib.Relational.Types (GlueIR)
import Logic.Glue.Lib.Relational.Var (var)

-- Keep Glue's original goal-first solve, including partial application.
-- Projection-first queries use the same solver with an implicit all.
solveWith :: GlueIR -> GlueIR
solveWith solve = Special $ \case
    output@(List _) : goals@(_ : _) | projection output ->
        query (output : goals) $ do
            condition <- eval (List (Symbol "all" : goals))
            values <- project output
            apply solve [condition, values]
    args -> apply solve args
  where
    query forms action = do
        outer <- getEnv
        putEnv (Env.pushFrame outer)
        result <- withTerms forms action
        putEnv outer
        pure result

    projection (List xs) = all projection xs
    projection (Symbol name) = isVariable name
    projection _ = False
    project (List xs) = List <$> mapM project xs
    project value = eval value

isVariable :: Text -> Bool
isVariable name = T.isPrefixOf "?" name && T.length name > 1

-- Named terms live in the current Glue frame, so ordinary closures can
-- capture them. Atom shorthand is temporary and never becomes a definition.
withTerms :: [GlueIR] -> Eval GlueIR -> Eval GlueIR
withTerms forms action = do
    outer <- getEnv
    let unbound name = case Env.lookupVar name outer of
            Right _ -> False
            Left _ -> True
        free = Set.filter unbound (Set.unions (map names forms))
        (variables, atoms) = Set.partition isVariable free
    scope <- foldM bindVariable outer variables
    local <- foldM bindAtom (Env.pushFrame scope) atoms
    putEnv local
    result <- action
    putEnv scope
    pure result
  where
    bindVariable env name = do
        value <- apply var [String (T.drop 1 name)]
        pure (Env.defineVar name value env)
    bindAtom env name = do
        value <- apply atom [String name]
        pure (Env.defineVar name value env)

    names (Symbol name) = Set.singleton name
    names (List (Symbol "quote" : _)) = Set.empty
    names (List (Symbol "solve" : _)) = Set.empty
    names (List (Symbol "def" : _)) = Set.empty
    names (List (Symbol op : args)) | not (isVariable op) = Set.unions (map names args)
    names (List xs) = Set.unions (map names xs)
    names _ = Set.empty
