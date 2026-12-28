module Logic.Glue.Lib.Prolog.Term (decodeTerm, decodePredicate, decodeGoal, permute, member) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Unique (hashUnique, newUnique)
import Glue.Eval (Eval, eval, liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, expectGoal, wrap)
import Logic.Prolog.Goal qualified as Goal
import Logic.Prolog.Predicate (Predicate, predicate)
import Logic.Prolog.Term qualified as Term
import Logic.Prolog.Variable (Variable (..))

-- | Decode source syntax as a first-order term. Names are local to the
-- clause or query when the solver freshens clauses.
decodeTerm :: GlueIR -> Eval (Term.Term Text)
decodeTerm raw = case raw of
    Symbol "_" -> do
        unique <- liftIO newUnique
        pure $ Term.Var (FreshVariable (negate (hashUnique unique) - 1))
    Symbol name
        | Just variable <- T.stripPrefix "?" name
        , not (T.null variable) -> pure $ Term.Var (NamedVariable (T.unpack variable))
        | otherwise -> pure $ Term.Atom name
    DottedSymbol name _ -> pure $ Term.Atom name
    List (Symbol "struct" : Symbol name : arguments) ->
        Term.Struct name <$> mapM decodeTerm arguments
    List values -> decodeList values
    _ -> bad ["logic term as a symbol or a named structure"] raw

-- A list may end with | followed by a term representing the remaining list.
decodeList :: [GlueIR] -> Eval (Term.Term Text)
decodeList values = do
    let (heads, rest) = break isTail values
    tailTerm <- case rest of
        [] -> pure Nothing
        [Symbol "|", tailExpr] -> Just <$> decodeTerm tailExpr
        _ -> bad ["list tail as | followed by one term"] (List rest)
    terms <- mapM decodeTerm heads
    pure $ maybe (Term.closed terms) (Term.open terms) tailTerm
  where
    isTail (Symbol "|") = True
    isTail _ = False

decodePredicate :: [GlueIR] -> Eval (Predicate Text)
decodePredicate (Symbol name : arguments)
    | not (T.isPrefixOf "?" name) = predicate name <$> mapM decodeTerm arguments
decodePredicate arguments = bad ["predicate name followed by logic terms"] (List arguments)

-- Resolve relation names against the selected program at search time.
-- This also permits recursive and forward references during definition.
decodeGoal :: GlueIR -> Eval (Goal.Goal Text)
decodeGoal (List [Symbol "equal", left, right]) =
    Goal.Unify <$> decodeTerm left <*> decodeTerm right
decodeGoal (List [Symbol "member", element, values]) =
    Goal.Member <$> decodeTerm element <*> decodeTerm values
decodeGoal (List [Symbol "permute", input, output]) =
    Goal.Permute <$> decodeTerm input <*> decodeTerm output
decodeGoal (List args@(Symbol _ : _)) = Goal.Call <$> decodePredicate args
decodeGoal expr = eval expr >>= expectGoal "goal"

-- | Permute a finite list.
permute :: GlueIR
permute = Special $ \case
    [input, output] -> do
        inputTerm <- decodeTerm input
        outputTerm <- decodeTerm output
        pure $ wrap $ LogicGoalValue (Goal.Permute inputTerm outputTerm)
    args -> bad ["two list terms"] (List args)

-- | Find an element in the known portion of a logical list.
member :: GlueIR
member = Special $ \case
    [element, values] -> do
        elementTerm <- decodeTerm element
        valuesTerm <- decodeTerm values
        pure $ wrap $ LogicGoalValue (Goal.Member elementTerm valuesTerm)
    args -> bad ["an element and a list"] (List args)
