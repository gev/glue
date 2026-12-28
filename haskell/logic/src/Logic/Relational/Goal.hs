{- | Relational goals independent of Glue and of any particular solver.

The constructors describe equality, disequality, conjunction, and
disjunction. A backend interprets this tree using its own search engine.
-}
module Logic.Relational.Goal (GoalExpr (..), goalVariables, termVariables, permutationGoals, resolvePermutationInputs) where

import Data.List (permutations)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Logic.Relational.Term (TermRef (..))

data GoalExpr
    = EqualExpr TermRef TermRef
    | DifferentExpr TermRef TermRef
    | PermuteExpr TermRef TermRef
    | ConjunctionExpr [GoalExpr]
    | DisjunctionExpr [GoalExpr]
    | DelayExpr Text [TermRef]
    deriving stock (Eq, Show)

goalVariables :: GoalExpr -> [Int]
goalVariables = \case
    EqualExpr left right -> termVariables left <> termVariables right
    DifferentExpr left right -> termVariables left <> termVariables right
    PermuteExpr left right -> termVariables left <> termVariables right
    ConjunctionExpr goals -> concatMap goalVariables goals
    DisjunctionExpr goals -> concatMap goalVariables goals
    DelayExpr _ args -> concatMap termVariables args

termVariables :: TermRef -> [Int]
termVariables (VariableRef unique _) = [unique]
termVariables (ValueRef _) = []
termVariables (ListRef items) = concatMap termVariables items
termVariables (ConsRef x xs) = termVariables x <> termVariables xs

-- Preserve a list supplied by a preceding equality, including bindings in
-- a rule head. The actual equality stays in the goal for normal unification.
resolvePermutationInputs :: GoalExpr -> GoalExpr
resolvePermutationInputs = resolve Map.empty
  where
    resolve env (ConjunctionExpr goals) = ConjunctionExpr (steps env goals)
    resolve env (DisjunctionExpr goals) = DisjunctionExpr (map (resolve env) goals)
    resolve env (PermuteExpr xs ys) = PermuteExpr (spine env xs) (spine env ys)
    resolve _ goal = goal

    steps _ [] = []
    steps env (goal : rest) = resolve env goal : steps (learn env goal) rest
    learn env (ConjunctionExpr goals) = foldl learn env goals
    learn env (EqualExpr x y) = case (spine env x, spine env y) of
        (a@VariableRef{}, b@ListRef{}) -> Map.insert a b env
        (a@ListRef{}, b@VariableRef{}) -> Map.insert b a env
        _ -> env
    learn env _ = env

    spine env (ConsRef x xs) = ConsRef x (spine env xs)
    spine env term = Map.findWithDefault term term env

-- Keep the factorial search out of variable collection and relation discovery.
-- As in Prolog, use the first closed list, retaining repeated occurrences.
permutationGoals :: TermRef -> TermRef -> [GoalExpr]
permutationGoals left right
    | Just xs <- closed left = choices xs right
    | Just ys <- closed right = choices ys left
    | otherwise = []
  where
    closed (ListRef xs) = Just xs
    closed (ConsRef x xs) = (x :) <$> closed xs
    closed _ = Nothing
    choices xs target = [EqualExpr target (ListRef order) | order <- permutations xs]
