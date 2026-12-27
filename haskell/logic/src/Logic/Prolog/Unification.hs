{- | First-order unification over finite terms.

Unification is the central matching operation in logic programming. Given
two terms and existing knowledge, it either finds a substitution that makes
them structurally identical or reports failure. For example, unifying
@pair(X, a)@ with @pair(b, Y)@ yields bindings for both variables. Symbols and
structure shape must agree; variables can be bound to terms.

This implementation uses the occurs check, so a variable cannot be bound to
a structure containing itself. The term model is finite trees, not rational
trees.
-}
module Logic.Prolog.Unification (unify) where

import Logic.Prolog.Substitution (Substitution)
import Logic.Prolog.Term (Term (..), Variable, closed, open)

{- | Extend the current substitution, if possible, so that the two terms
become identical. 'Nothing' means no finite-tree unifier exists.
-}
unify :: (Eq symbol) => Substitution symbol -> Term symbol -> Term symbol -> Maybe (Substitution symbol)
unify substitution left right =
    case (walk substitution left, walk substitution right) of
        -- The same variable is already equal to itself. Two different
        -- variables can be made equal by linking one to the other.
        (Var leftVariable, Var rightVariable)
            | leftVariable == rightVariable -> Just substitution
            | otherwise -> Just ((leftVariable, Var rightVariable) : substitution)
        -- A variable can stand for any term, provided the occurs check allows
        -- that binding.
        (Var variable, term) -> bind variable term
        (term, Var variable) -> bind variable term
        -- Constants have no internal structure to solve: their symbols must
        -- be equal.
        (Atom leftAtom, Atom rightAtom)
            | leftAtom == rightAtom -> Just substitution
            | otherwise -> Nothing
        -- Equal function symbols and arities reduce the problem to unifying
        -- each pair of corresponding arguments.
        (Struct leftName leftArgs, Struct rightName rightArgs)
            | leftName == rightName && length leftArgs == length rightArgs ->
                unifyPairs substitution (zip leftArgs rightArgs)
            | otherwise -> Nothing
        (Sequence xs tx, Sequence ys ty) -> match substitution xs tx ys ty
        -- Different term constructors (for example, an atom and a structure)
        -- cannot denote the same syntactic term in this model.
        _ -> Nothing
  where
    -- Match the shared prefix once, then bind the shorter side's tail.
    match s (x:xs) tx (y:ys) ty = do
        s' <- unify s x y
        match s' xs tx ys ty
    match s [] Nothing [] Nothing = Just s
    match s [] (Just t) ys ty = unify s t (suffix ys ty)
    match s xs tx [] (Just t) = unify s (suffix xs tx) t
    match _ _ _ _ _ = Nothing
    suffix xs = maybe (closed xs) (open xs)

    bind variable term
        -- Reject X = f(X): satisfying it would require an infinite term
        -- f(f(f(...))).
        | occursIn substitution variable term = Nothing
        | otherwise = Just ((variable, term) : substitution)

{- | Unify corresponding arguments of two structures. Each equation is solved
under bindings from all earlier equations, because one binding can affect
later arguments.
-}
unifyPairs :: (Eq symbol) => Substitution symbol -> [(Term symbol, Term symbol)] -> Maybe (Substitution symbol)
unifyPairs = foldl step . Just
  where
    step Nothing _ = Nothing
    step (Just substitution) (left, right) = unify substitution left right

{- | Resolve a variable at the outermost position by following its current
binding, if any. Compound children are handled when their parent structure
is decomposed into argument equations.
-}
walk :: Substitution symbol -> Term symbol -> Term symbol
walk substitution term =
    case term of
        Sequence [] (Just t) -> walk substitution t
        Var variable ->
            case lookup variable substitution of
                Nothing -> term
                Just replacement -> walk substitution replacement
        _ -> term

{- | Check whether a variable occurs anywhere inside a term after current
bindings are followed. This is the finite-tree occurs check.
-}
occursIn :: Substitution symbol -> Variable -> Term symbol -> Bool
occursIn substitution variable term =
    case walk substitution term of
        Var other -> variable == other
        Atom _ -> False
        Sequence xs t -> any (occursIn substitution variable) xs || any (occursIn substitution variable) t
        Struct _ arguments -> any (occursIn substitution variable) arguments
