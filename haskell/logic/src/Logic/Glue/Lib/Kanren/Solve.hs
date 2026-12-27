module Logic.Glue.Lib.Kanren.Solve (solve) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Syntax (solveWith)
import Logic.Glue.Lib.Relational.Types
    ( GlueIR
    , expectGoal
    , expectProjection
    , formatAnswers
    , projectAnswer
    )
import Logic.Relational.Goal (GoalExpr (..))
import Logic.Relational.Projection (Projection, projectionVariables)
import Logic.Relational.Term (TermRef (..))
import Logic.Kanren qualified as K

solve :: GlueIR
solve = solveWith $ NativeFunc $ \goalValue -> pure $ NativeFunc $ \projectionValue -> do
    goal <- expectGoal "solve goal" goalValue
    projection <- expectProjection "solve projection" projectionValue
    let variables = uniqueVariables (projectionVariables projection)
        variableIds = [unique | VariableRef unique _ <- variables]
        resultTerm = K.KStruct "GlueAnswer" (map toKanrenTerm variables)
        answers =
            K.runKanren 10000 $ \answer ->
                K.conj [compileGoal goal, K.eq answer resultTerm]
    pure $ formatAnswers (map (answerObject projection variableIds) answers)

compileGoal :: GoalExpr -> K.Goal Text
compileGoal = \case
    EqualExpr left right -> K.eq (toKanrenTerm left) (toKanrenTerm right)
    DifferentExpr left right -> K.neq (toKanrenTerm left) (toKanrenTerm right)
    ConjunctionExpr goals -> K.conj (map compileGoal goals)
    DisjunctionExpr goals -> K.disj (map compileGoal goals)

toKanrenTerm :: TermRef -> K.Term Text
toKanrenTerm = \case
    VariableRef unique _ -> K.KVar (negativeId unique)
    ValueRef value -> K.KAtom value
    ListRef items -> K.KStruct "GlueList" (map toKanrenTerm items)

negativeId :: Int -> Int
negativeId value = negate (abs value + 1)

uniqueVariables :: [TermRef] -> [TermRef]
uniqueVariables = foldl add []
  where
    add known variable@(VariableRef unique _) =
        if any (hasId unique) known then known else known <> [variable]
    add known _ = known
    hasId unique (VariableRef other _) = unique == other
    hasId _ _ = False

answerObject :: Projection -> [Int] -> K.Term Text -> GlueIR
answerObject projection ids answer =
    case answer of
        K.KStruct "GlueAnswer" values ->
            let bindings = Map.fromList (zip ids values)
             in projectAnswer (lookupValue bindings) projection
        other -> Object (Map.singleton "unexpected" (String (T.pack (show other))))
  where
    lookupValue bindings unique =
        maybe (Symbol ("?_" <> T.pack (show unique))) termToIR (Map.lookup unique bindings)

termToIR :: K.Term Text -> GlueIR
termToIR = \case
    K.KVar variable -> Symbol ("?_" <> T.pack (show variable))
    K.KAtom value -> Symbol value
    K.KStruct "GlueList" items -> List (map termToIR items)
    K.KStruct name fields -> List (Symbol name : map termToIR fields)
