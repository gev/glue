module Logic.Glue.Lib.TypedKanren.Solve (solve) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (solveWith)
import Logic.Glue.Lib.Relational.Types (GlueIR, expectGoal, expectProjection, formatAnswers, projectAnswer)
import Logic.Relational.Goal (GoalExpr (..))
import Logic.Relational.Projection (Projection, projectionVariables)
import Logic.Relational.Term (TermRef (..))
import Logic.TypedKanren.Atom (Datum (..), LogicAtom (..), LogicDatum (..))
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
        formatAnswers
            ( map
                (answerObject projection projectedVariables)
                (take 10000 (mapMaybe extractAnswer answers))
            )

solveGoal
    :: GoalExpr
    -> [Int]
    -> [TermRef]
    -> Term [Datum]
    -> Goal ()
solveGoal expression variableIds projection answer = do
    terms <- allocateTerms variableIds
    compileGoal terms expression
    answer === termList [lookupTerm terms ref | ref <- projection]

termList :: [Term Datum] -> Term [Datum]
termList [] = Value LogicNil
termList (value : rest) = Value (LogicCons value (termList rest))

allocateTerms :: [Int] -> Goal (Map.Map Int (Term Datum))
allocateTerms [] = pure Map.empty
allocateTerms (unique : rest) = do
    term <- fresh
    remaining <- allocateTerms rest
    pure (Map.insert unique term remaining)

compileGoal :: Map.Map Int (Term Datum) -> GoalExpr -> Goal ()
compileGoal terms = \case
    EqualExpr left right -> lookupTerm terms left === lookupTerm terms right
    DifferentExpr left right -> lookupTerm terms left =/= lookupTerm terms right
    ConjunctionExpr goals -> conjMany (map (compileGoal terms) goals)
    DisjunctionExpr goals -> disjMany (map (compileGoal terms) goals)

lookupTerm :: Map.Map Int (Term Datum) -> TermRef -> Term Datum
lookupTerm terms = \case
    VariableRef unique _ -> terms Map.! unique
    ValueRef value -> inject' (Atom (LogicAtom value))
    ListRef items -> Value (ItemsTerm (termList (map (lookupTerm terms) items)))

goalVariables :: GoalExpr -> [Int]
goalVariables = \case
    EqualExpr left right -> termVariables left <> termVariables right
    DifferentExpr left right -> termVariables left <> termVariables right
    ConjunctionExpr goals -> concatMap goalVariables goals
    DisjunctionExpr goals -> concatMap goalVariables goals

termVariables :: TermRef -> [Int]
termVariables (VariableRef unique _) = [unique]
termVariables (ValueRef _) = []
termVariables (ListRef items) = concatMap termVariables items

uniqueVariables :: [TermRef] -> [TermRef]
uniqueVariables = foldl add []
  where
    add known variable@(VariableRef unique _) =
        if any (hasId unique) known then known else known <> [variable]
    add known _ = known
    hasId unique (VariableRef other _) = unique == other
    hasId _ _ = False

extractAnswer :: Term [Datum] -> Maybe [Datum]
extractAnswer = extract'

answerObject :: Projection -> [TermRef] -> [Datum] -> GlueIR
answerObject projection variables values =
    projectAnswer lookupValue projection
  where
    ids = [unique | VariableRef unique _ <- variables]
    bindings = Map.fromList (zip ids values)
    lookupValue unique =
        maybe (Symbol ("?_" <> T.pack (show unique))) datumToIR (Map.lookup unique bindings)

datumToIR :: Datum -> GlueIR
datumToIR (Atom (LogicAtom value)) = Symbol value
datumToIR (Items items) = List (map datumToIR items)
