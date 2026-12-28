module Logic.Glue.Lib.Kanren.Solve (solve) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (..))
import Logic.Glue.Lib.Relational.Delay (Relations, invoke, prepareRelations)
import Logic.Glue.Lib.Relational.Syntax (solveWith)
import Logic.Glue.Lib.Relational.Types
    ( GlueIR
    , expectGoal
    , expectProjection
    , formatAnswers
    , prepend
    , projectAnswer
    )
import Logic.Relational.Goal (GoalExpr (..), permutationGoals, resolvePermutationInputs)
import Logic.Relational.Projection (Projection, projectionVariables)
import Logic.Relational.Term (TermRef (..))
import Logic.Kanren qualified as K

solve :: GlueIR
solve = solveWith $ NativeFunc $ \goalValue -> pure $ NativeFunc $ \projectionValue -> do
    goal <- resolvePermutationInputs <$> expectGoal "solve goal" goalValue
    (relations, _) <- prepareRelations goal
    projection <- expectProjection "solve projection" projectionValue
    let variables = uniqueVariables (projectionVariables projection)
        variableIds = [unique | VariableRef unique _ <- variables]
        resultTerm = K.KStruct "GlueAnswer" (map (toKanrenTerm Map.empty) variables)
        answers =
            K.runKanren 10000 $ \answer ->
                K.conj [compileGoal relations Map.empty goal, K.eq answer resultTerm]
    pure $ formatAnswers (map (answerObject projection variableIds) answers)

compileGoal :: Relations -> Map.Map Int (K.Term Text) -> GoalExpr -> K.Goal Text
compileGoal relations terms = \case
    EqualExpr left right -> K.eq (term left) (term right)
    DifferentExpr left right -> K.neq (term left) (term right)
    ConjunctionExpr goals -> K.conj (map (compileGoal relations terms) goals)
    DisjunctionExpr goals -> K.disj (map (compileGoal relations terms) goals)
    PermuteExpr left right -> K.disj (map (compileGoal relations terms) (permutationGoals left right))
    DelayExpr name args -> K.delay $ \() ->
        invoke K.fresh relations name (map term args) terms (compileGoal relations)
  where
    term = toKanrenTerm terms

toKanrenTerm :: Map.Map Int (K.Term Text) -> TermRef -> K.Term Text
toKanrenTerm terms = \case
    VariableRef unique _ -> Map.findWithDefault (K.KVar (negativeId unique)) unique terms
    ValueRef value -> K.KAtom value
    ListRef items -> foldr cons (K.KStruct "GlueList" []) (map (toKanrenTerm terms) items)
    ConsRef x xs -> cons (toKanrenTerm terms x) (toKanrenTerm terms xs)
  where
    cons x xs = K.KStruct "GlueCons" [x, xs]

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
    K.KStruct "GlueList" [] -> List []
    K.KStruct "GlueCons" [x, xs] -> prepend (termToIR x) (termToIR xs)
    K.KStruct name fields -> List (Symbol name : map termToIR fields)
