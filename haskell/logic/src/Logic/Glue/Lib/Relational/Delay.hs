{-# LANGUAGE TypeApplications #-}

-- | Suspend a relation call without evaluating it in Glue.
module Logic.Glue.Lib.Relational.Delay
    ( delay, member, Relations, prepareRelations, invoke ) where

import Control.Monad (replicateM)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Glue.Eval (Eval, apply, eval)
import Glue.IR (IR (..), extractValue)
import Logic.Glue.Lib.Relational.Syntax (binaryGoal, readTerm, withTerms)
import Logic.Glue.Lib.Relational.Types (GlueIR, RelValue (..), bad, expectGoal, expectTerm, wrap)
import Logic.Glue.Lib.Relational.Var (var)
import Logic.Relational.Goal (GoalExpr (..), goalVariables, resolvePermutationInputs, termVariables)
import Logic.Relational.Term (TermRef (..))

delay :: GlueIR
delay = Special $ \case
    [List (Symbol name : args)] -> withTerms args do
        terms <- mapM (readTerm "delayed argument") args
        pure $ wrap $ GoalValue (DelayExpr name terms)
    args -> bad ["a delayed relation call"] (List args)

-- Compile each reachable definition once. A back edge refers to a name,
-- so even a mutually recursive program has a finite representation.
data Relation = Relation [Int] [Int] GoalExpr

type Relations = Map.Map Text Relation

-- Both backends use the same head/tail relation. Literal lists can skip
-- the recursive search because every possible element is already visible.
member :: GlueIR
member = binaryGoal "member" membership
  where
    membership value (ListRef xs) = DisjunctionExpr (map (EqualExpr value) xs)
    membership value xs = DelayExpr "member" [value, xs]

-- Indices here are template slots, replaced by invoke on every call.
memberRelation :: Relation
memberRelation = Relation [0, 1] [2, 3] $
    ConjunctionExpr
        [ EqualExpr xs (ConsRef first rest)
        , DisjunctionExpr [EqualExpr value first, DelayExpr "member" [value, rest]]
        ]
  where
    value = VariableRef 0 "value"
    xs = VariableRef 1 "xs"
    first = VariableRef 2 "head"
    rest = VariableRef 3 "tail"

prepareRelations :: GoalExpr -> Eval (Relations, [Int])
prepareRelations expression = collect (Map.singleton "member" memberRelation) [] (calls expression)
  where
    calls (DelayExpr name args) = [(name, length args)]
    calls (ConjunctionExpr goals) = concatMap calls goals
    calls (DisjunctionExpr goals) = concatMap calls goals
    calls _ = []

    collect known shared [] = pure (known, shared)
    collect known shared ((name, arity) : rest) =
        case Map.lookup name known of
            Just (Relation params _ _) | length params == arity -> collect known shared rest
            Just _ -> bad ["consistent delayed relation arity"] (Symbol name)
            Nothing -> do
                function <- eval (Symbol name)
                case function of
                    Closure params _ env | length params == arity -> do
                        inputs <- replicateM arity (apply var [String "arg"])
                        refs <- mapM (expectTerm name) inputs
                        body <- resolvePermutationInputs <$> (apply function inputs >>= expectGoal name)
                        let ids = concatMap termVariables refs
                            captured = foldMap (foldMap captures) env
                            free = Set.fromList (goalVariables body) Set.\\ Set.fromList ids
                            locals = Set.toList (free Set.\\ captured)
                            external = Set.toList (Set.intersection free captured)
                            relation = Relation ids locals body
                        collect (Map.insert name relation known) (external <> shared) (calls body <> rest)
                    _ -> bad ["Glue relation matching the delayed argument count"] (Symbol name)

    captures (NativeValue value) = case extractValue @RelValue value of
        Just (TermValue term) -> Set.fromList (termVariables term)
        Just (GoalValue goal) -> Set.fromList (goalVariables goal)
        Nothing -> Set.empty
    captures (List values) = foldMap captures values
    captures (Object fields) = foldMap captures fields
    captures _ = Set.empty

-- Bind formals to the caller's terms and allocate independent locals at
-- each depth, using the backend's own logic-variable allocator.
invoke
    :: ((term -> goal) -> goal)
    -> Relations
    -> Text
    -> [term]
    -> Map.Map Int term
    -> (Map.Map Int term -> GoalExpr -> goal)
    -> goal
invoke fresh relations name args outer compile =
    allocate (Map.union (Map.fromList (zip params args)) outer) locals
  where
    Relation params locals body = relations Map.! name
    allocate terms [] = compile terms body
    allocate terms (key : rest) = fresh $ \value -> allocate (Map.insert key value terms) rest
