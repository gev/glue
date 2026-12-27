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
    expectGoal,
    expectRelation,
    expectProgram,
    answerObject,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval)
import Glue.IR (IR (..), extractValue, hostValue)
import Logic.Glue.Types (GlueIR, bad)
import Logic.Prolog.Clause (Clause)
import Logic.Prolog.Goal (Goal)
import Logic.Prolog.Program (Program)
import Logic.Prolog.Substitution (Substitution, reify)
import Logic.Prolog.Term (Term (Var, Atom, Struct))
import Logic.Prolog.Term qualified as Term
import Logic.Prolog.Variable (Variable (..))

-- | Concrete, typed payloads that the Glue script can compose but not inspect.
data LogicValue
    = LogicGoalValue (Goal Text)
    | LogicRelationValue [Clause Text]
    | LogicProgramValue (Program Text)

wrap :: LogicValue -> GlueIR
wrap = NativeValue . hostValue

expectLogicValue :: Text -> GlueIR -> Eval LogicValue
expectLogicValue label = \case
    NativeValue value -> case extractValue @LogicValue value of
        Just result -> pure result
        Nothing -> bad [label <> " created by the logic module"] (NativeValue value)
    got -> bad [label <> " created by the logic module"] got

expectGoal :: Text -> GlueIR -> Eval (Goal Text)
expectGoal label value = expectLogicValue label value >>= \case
    LogicGoalValue goal -> pure goal
    _ -> bad [label <> " must be a logic goal"] value

expectRelation :: Text -> GlueIR -> Eval [Clause Text]
expectRelation label value = expectLogicValue label value >>= \case
    LogicRelationValue clauses -> pure clauses
    _ -> bad [label <> " must be a relation"] value

expectProgram :: Text -> GlueIR -> Eval (Program Text)
expectProgram label value = expectLogicValue label value >>= \case
    LogicProgramValue value' -> pure value'
    _ -> bad [label <> " must be a logic program"] value

answerObject :: [Variable] -> Substitution Text -> GlueIR
answerObject variables substitution =
    Object . Map.fromList $ map binding variables
  where
    binding variable@(NamedVariable name) =
        (T.pack name, termToIR $ reify (Var variable) substitution)
    binding variable@(FreshVariable index) =
        ("_" <> T.pack (show index), termToIR $ reify (Var variable) substitution)

termToIR :: Term Text -> GlueIR
termToIR term = case term of
    Term.Sequence xs t ->
        let tailItems = case t of
                Nothing -> []
                Just rest -> [List [Symbol "quote", Symbol "|"], termToIR rest]
         in List (Symbol "#" : (map termToIR xs ++ tailItems))
    Var (NamedVariable name) -> List [Symbol "quote", Symbol ("?" <> T.pack name)]
    Var (FreshVariable index) -> List [Symbol "quote", Symbol ("?_" <> T.pack (show index))]
    Atom name -> Symbol name
    Struct name arguments -> List (Symbol "#" : List [Symbol "quote", Symbol name] : map termToIR arguments)
