module Logic.Glue.Lib.Prolog.Term (decodeTerm, decodePredicate, goal, permute, member) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Unique (hashUnique, newUnique)
import Glue.Eval (Eval, liftIO)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, wrap)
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

-- | Build a goal directly from a relation name and its terms.
goal :: GlueIR
goal = Special $ \args -> do
    p <- decodePredicate args
    pure $ wrap $ LogicGoalValue (Goal.Call p)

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
