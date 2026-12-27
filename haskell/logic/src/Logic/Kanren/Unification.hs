{- | Finite-tree unification for Kanren terms, with the occurs check.

Unification either extends a substitution so two terms become equal or fails
when their constructors differ or a variable would occur inside itself.
-}
module Logic.Kanren.Unification (unify) where

import Logic.Kanren.Substitution (Substitution, occurs, walk)
import Logic.Kanren.Term (Term (..))

unify :: (Eq symbol) => Substitution symbol -> Term symbol -> Term symbol -> Maybe (Substitution symbol)
unify substitution left right =
    case (walk substitution left, walk substitution right) of
        (KVar x, KVar y)
            | x == y -> Just substitution
            | otherwise -> Just ((x, KVar y) : substitution)
        (KVar variable, term) -> bind variable term
        (term, KVar variable) -> bind variable term
        (KAtom x, KAtom y)
            | x == y -> Just substitution
            | otherwise -> Nothing
        (KStruct x xs, KStruct y ys)
            | x == y && length xs == length ys -> unifyPairs substitution (zip xs ys)
            | otherwise -> Nothing
        _ -> Nothing
  where
    bind variable term
        | occurs substitution variable term = Nothing
        | otherwise = Just ((variable, term) : substitution)

unifyPairs :: (Eq symbol) => Substitution symbol -> [(Term symbol, Term symbol)] -> Maybe (Substitution symbol)
unifyPairs = foldl step . Just
  where
    step Nothing _ = Nothing
    step (Just substitution) (left, right) = unify substitution left right
