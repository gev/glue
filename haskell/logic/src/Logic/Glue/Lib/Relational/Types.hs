{-# LANGUAGE TypeApplications #-}

{- | Shared values exchanged between Glue and the relational backends.

Glue constructs a small goal tree. The backends interpret that tree using
their own search and unification engines; puzzle relations live in Glue.
-}
module Logic.Glue.Lib.Relational.Types
    ( GlueIR
    , RelValue (..)
    , wrap
    , expectValue
    , expectTerm
    , expectGoal
    , expectTerms
    , expectGoals
    , expectProjection
    , prepend
    , projectAnswer
    , formatAnswers
    , bad
    ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval)
import Glue.IR (IR (..), extractValue, hostValue)
import Logic.Glue.Types (GlueIR, bad)
import Logic.Relational.Goal (GoalExpr (..))
import Logic.Relational.Projection (Projection (..), projectionIsFlat)
import Logic.Relational.Term (TermRef (..))

data RelValue = TermValue TermRef | GoalValue GoalExpr
    deriving stock (Show)

wrap :: RelValue -> GlueIR
wrap = NativeValue . hostValue

expectValue :: Text -> GlueIR -> Eval RelValue
expectValue label = \case
    NativeValue value -> case extractValue @RelValue value of
        Just result -> pure result
        Nothing -> bad [label <> " created by relational bindings"] (NativeValue value)
    got -> bad [label <> " created by relational bindings"] got

expectTerm :: Text -> GlueIR -> Eval TermRef
expectTerm label (List items) = ListRef <$> mapM element items
  where
    element (Symbol name) = pure (ValueRef name)
    element value = expectTerm label value
expectTerm label value = expectValue label value >>= \case
    TermValue term -> pure term
    _ -> bad [label <> " must be a relational term"] value

expectGoal :: Text -> GlueIR -> Eval GoalExpr
expectGoal label value = expectValue label value >>= \case
    GoalValue goal -> pure goal
    _ -> bad [label <> " must be a relational goal"] value

expectTerms :: Text -> GlueIR -> Eval [TermRef]
expectTerms label = \case
    List values -> mapM (expectTerm label) values
    got -> bad [label <> " as a Glue list"] got

expectGoals :: Text -> GlueIR -> Eval [GoalExpr]
expectGoals label = \case
    List values -> mapM (expectGoal label) values
    got -> bad [label <> " as a Glue list"] got

-- Normalize the shorthand into a record before either engine searches.
expectProjection :: Text -> GlueIR -> Eval Projection
expectProjection label = \case
    Object fields -> ProjectionObject <$> traverse parseProjection fields
    List values -> do
        items <- mapM parseProjection values
        let rows = ProjectionList items
        pure $ ProjectionObject $
            if projectionIsFlat rows
                then Map.fromList [(name, item) | item@(ProjectionTerm (VariableRef _ name)) <- items]
                else Map.singleton "rows" rows
    got -> bad [label <> " as an object or list of logic variables"] got
  where
    parseProjection (Object fields) = ProjectionObject <$> traverse parseProjection fields
    parseProjection (List values) = ProjectionList <$> mapM parseProjection values
    parseProjection value = do
        term <- expectTerm label value
        case term of
            variable@(VariableRef _ _) -> pure (ProjectionTerm variable)
            _ -> bad [label <> " containing only logic variables"] value

-- Preserve the tail when displaying a pair with an open end.
prepend :: GlueIR -> GlueIR -> GlueIR
prepend x (List xs) = List (x : xs)
prepend x tailValue = List [x, Symbol "|", tailValue]

projectAnswer :: (Int -> GlueIR) -> Projection -> GlueIR
projectAnswer lookupVariable = go
  where
    go (ProjectionTerm (VariableRef unique _)) = lookupVariable unique
    go (ProjectionTerm (ValueRef value)) = Symbol value
    go (ProjectionTerm (ListRef terms)) = List (map (go . ProjectionTerm) terms)
    go (ProjectionTerm (ConsRef x xs)) = prepend (go (ProjectionTerm x)) (go (ProjectionTerm xs))
    go (ProjectionList items) = List (map go items)
    go (ProjectionObject fields) = Object (fmap go fields)

-- Match Prolog's solve convention for zero, one and multiple answers.
formatAnswers :: [GlueIR] -> GlueIR
formatAnswers [answer] = answer
formatAnswers answers = List answers
