{-# LANGUAGE TypeApplications #-}

{- | Shared, opaque payload types and argument decoders for Glue bindings.

The public Glue module exposes constructors as callable values. Values made
by those functions are packed into NativeValue and are only unpacked by the
other bindings in this package.
-}
module Logic.Glue.Lib.Prolog.Types (
    GlueIR,
    LogicValue (..),
    wrap,
    bad,
    expectLogicValue,
    expectTerm,
    expectPredicate,
    expectGoal,
    expectClause,
    expectProgram,
    symbolArgument,
    termList,
    goalList,
    clauseList,
    answerObject,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval)
import Glue.IR (IR (..), extractValue, hostValue)
import Logic.Glue.Types (GlueIR, bad, symbolArgument)
import Logic.Prolog.Clause (Clause)
import Logic.Prolog.Goal (Goal)
import Logic.Prolog.Predicate (Predicate (..))
import Logic.Prolog.Program (Program)
import Logic.Prolog.Substitution (Substitution, reify)
import Logic.Prolog.Term (Term (..))
import Logic.Prolog.Variable (Variable (..))

-- | Concrete, typed payloads that the Glue script can compose but not inspect.
data LogicValue
    = LogicTermValue (Term Text)
    | LogicPredicateValue (Predicate Text)
    | LogicGoalValue (Goal Text)
    | LogicClauseValue (Clause Text)
    | LogicProgramValue (Program Text)

wrap :: LogicValue -> GlueIR
wrap = NativeValue . hostValue

expectLogicValue :: Text -> GlueIR -> Eval LogicValue
expectLogicValue label = \case
    NativeValue value -> case extractValue @LogicValue value of
        Just result -> pure result
        Nothing -> bad [label <> " created by the logic module"] (NativeValue value)
    got -> bad [label <> " created by the logic module"] got

expectTerm :: Text -> GlueIR -> Eval (Term Text)
expectTerm label value = expectLogicValue label value >>= \case
    LogicTermValue term -> pure term
    _ -> bad [label <> " must be a logic term"] value

expectPredicate :: Text -> GlueIR -> Eval (Predicate Text)
expectPredicate label value = expectLogicValue label value >>= \case
    LogicPredicateValue predicateValue -> pure predicateValue
    _ -> bad [label <> " must be a logic predicate"] value

expectGoal :: Text -> GlueIR -> Eval (Goal Text)
expectGoal label value = expectLogicValue label value >>= \case
    LogicGoalValue goal -> pure goal
    _ -> bad [label <> " must be a logic goal"] value

expectClause :: Text -> GlueIR -> Eval (Clause Text)
expectClause label value = expectLogicValue label value >>= \case
    LogicClauseValue clause -> pure clause
    _ -> bad [label <> " must be a logic clause"] value

expectProgram :: Text -> GlueIR -> Eval (Program Text)
expectProgram label value = expectLogicValue label value >>= \case
    LogicProgramValue value' -> pure value'
    _ -> bad [label <> " must be a logic program"] value

termList :: Text -> GlueIR -> Eval [Term Text]
termList label = \case
    List values -> mapM (expectTerm label) values
    got -> bad [label <> " as a Glue list"] got

goalList :: Text -> GlueIR -> Eval [Goal Text]
goalList label = \case
    List values -> mapM (expectGoal label) values
    got -> bad [label <> " as a Glue list"] got

clauseList :: Text -> GlueIR -> Eval [Clause Text]
clauseList label = \case
    List values -> mapM (expectClause label) values
    got -> bad [label <> " as a Glue list"] got

-- | Build a Glue expression for one answer, keyed by query variable names.
answerObject :: [Variable] -> Substitution Text -> GlueIR
answerObject variables substitution =
    Object . Map.fromList $ map binding variables
  where
    binding variable@(NamedVariable name) =
        (T.pack name, termToIR $ reify (Var variable) substitution)
    binding variable@(FreshVariable index) =
        ("_" <> T.pack (show index), termToIR $ reify (Var variable) substitution)

termToIR :: Term Text -> GlueIR
termToIR term = case asList term of
    Just elements -> List (Symbol "#" : map termToIR elements)
    Nothing -> case term of
        Var (NamedVariable name) -> List [Symbol "quote", Symbol ("?" <> T.pack name)]
        Var (FreshVariable index) -> List [Symbol "quote", Symbol ("?_" <> T.pack (show index))]
        Atom name -> Symbol name
        Struct name arguments -> List (Symbol "#" : List [Symbol "quote", Symbol name] : map termToIR arguments)
  where
    asList (Atom "nil") = Just []
    asList (Struct "cons" [headTerm, tailTerm]) = (headTerm :) <$> asList tailTerm
    asList _ = Nothing
