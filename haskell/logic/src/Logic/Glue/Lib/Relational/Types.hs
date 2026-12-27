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
    , bad
    ) where

import Data.Text (Text)
import Glue.Eval (Eval)
import Glue.IR (IR (..), extractValue, hostValue)
import Logic.Glue.Types (GlueIR, bad)
import Logic.Relational.Goal (GoalExpr (..))
import Logic.Relational.Projection (Projection (..))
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

expectProjection :: Text -> GlueIR -> Eval Projection
expectProjection label = \case
    List values -> ProjectionList <$> mapM parseProjection values
    got -> bad [label <> " as a nested Glue list of logic variables"] got
  where
    parseProjection (List values) = ProjectionList <$> mapM parseProjection values
    parseProjection value = do
        term <- expectTerm label value
        case term of
            variable@(VariableRef _ _) -> pure (ProjectionTerm variable)
            _ -> bad [label <> " containing only logic variables"] value

