module Logic.Glue.Lib.TypedKanren.Solve (solve) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (solveWith)
import Logic.Glue.Lib.Relational.Types (GlueIR, expectGoal, expectProjection)
import Logic.Relational.Goal (GoalExpr (..))
import Logic.Relational.Projection (Projection (..), projectionIsFlat, projectionVariables)
import Logic.Relational.Term (TermRef (..))
import Logic.TypedKanren.Atom (LogicAtom (..))
import Kanren.Core (Term (..), extract', inject')
import Kanren.Goal
    ( Goal
    , (===)
    , (=/=)
    , conjMany
    , disjMany
    , fresh
    , run
    )
import Kanren.LogicalBase (LogicList (..))

solve :: GlueIR
solve = solveWith $ NativeFunc $ \goalValue -> pure $ NativeFunc $ \projectionValue -> do
    goal <- expectGoal "solve goal" goalValue
    projection <- expectProjection "solve projection" projectionValue
    let projectedVariables = uniqueVariables (projectionVariables projection)
        variableIds =
            nub
                ( goalVariables goal
                    <> [unique | VariableRef unique _ <- projectedVariables]
                )
        answers = run (solveGoal goal variableIds projectedVariables)
    pure $
        List
            ( map
                (answerObject projection projectedVariables)
                (take 10000 (mapMaybe extractAnswer answers))
            )

solveGoal
    :: GoalExpr
    -> [Int]
    -> [TermRef]
    -> Term [LogicAtom]
    -> Goal ()
solveGoal expression variableIds projection answer = do
    terms <- allocateTerms variableIds
    compileGoal terms expression
    answer === termList [lookupTerm terms ref | ref <- projection]

termList :: [Term LogicAtom] -> Term [LogicAtom]
termList [] = Value LogicNil
termList (value : rest) = Value (LogicCons value (termList rest))

allocateTerms :: [Int] -> Goal (Map.Map Int (Term LogicAtom))
allocateTerms [] = pure Map.empty
allocateTerms (unique : rest) = do
    term <- fresh
    remaining <- allocateTerms rest
    pure (Map.insert unique term remaining)

compileGoal :: Map.Map Int (Term LogicAtom) -> GoalExpr -> Goal ()
compileGoal terms = \case
    EqualExpr left right -> lookupTerm terms left === lookupTerm terms right
    DifferentExpr left right -> lookupTerm terms left =/= lookupTerm terms right
    ConjunctionExpr goals -> conjMany (map (compileGoal terms) goals)
    DisjunctionExpr goals -> disjMany (map (compileGoal terms) goals)

lookupTerm :: Map.Map Int (Term LogicAtom) -> TermRef -> Term LogicAtom
lookupTerm terms = \case
    VariableRef unique _ -> terms Map.! unique
    ValueRef value -> inject' (LogicAtom value)

goalVariables :: GoalExpr -> [Int]
goalVariables = \case
    EqualExpr left right -> termVariables left <> termVariables right
    DifferentExpr left right -> termVariables left <> termVariables right
    ConjunctionExpr goals -> concatMap goalVariables goals
    DisjunctionExpr goals -> concatMap goalVariables goals

termVariables :: TermRef -> [Int]
termVariables (VariableRef unique _) = [unique]
termVariables (ValueRef _) = []

uniqueVariables :: [TermRef] -> [TermRef]
uniqueVariables = foldl add []
  where
    add known variable@(VariableRef unique _) =
        if any (hasId unique) known then known else known <> [variable]
    add known _ = known
    hasId unique (VariableRef other _) = unique == other
    hasId _ _ = False

extractAnswer :: Term [LogicAtom] -> Maybe [LogicAtom]
extractAnswer = extract'

answerObject :: Projection -> [TermRef] -> [LogicAtom] -> GlueIR
answerObject projection variables values =
    let bindings = Map.fromList (zip ids values)
     in if projectionIsFlat projection
            then
                Object . Map.fromList $
                    [(name, atomToIR value) | (name, value) <- flatBindings variables values]
            else project bindings projection
  where
    ids = [unique | VariableRef unique _ <- variables]
    flatBindings refs answers =
        zipWith (\ref value -> (termName ref, value)) refs answers

project :: Map.Map Int LogicAtom -> Projection -> GlueIR
project bindings = \case
    ProjectionTerm (VariableRef unique _) ->
        maybe (Symbol ("?_" <> T.pack (show unique))) atomToIR (Map.lookup unique bindings)
    ProjectionTerm (ValueRef value) -> Symbol value
    ProjectionList values -> List (map (project bindings) values)

termName :: TermRef -> Text
termName (VariableRef _ name) = name
termName (ValueRef value) = value

atomToIR :: LogicAtom -> GlueIR
atomToIR (LogicAtom value) = Symbol value
