{- | Relational goals and their basic logical combinators.

A goal maps a search state to the states satisfying a relation. Equality
performs unification; disequality records a constraint that is rechecked as
substitutions grow.
-}
module Logic.Kanren.Goal
    ( Goal (..)
    , eq
    , neq
    , fresh
    , conj
    , disj
    , delay
    )
where

import Logic.Kanren.State (State (..))
import Logic.Kanren.Substitution (Substitution)
import Logic.Kanren.Term (Term (..))
import Logic.Kanren.Unification (unify)

newtype Goal symbol = Goal {runGoal :: State symbol -> [State symbol]}

eq :: (Eq symbol) => Term symbol -> Term symbol -> Goal symbol
eq left right = Goal \state ->
    case unify (stateSubstitution state) left right of
        Nothing -> []
        Just substitution ->
            case checkDisequalities substitution (stateDisequalities state) of
                Nothing -> []
                Just disequalities -> [state {stateSubstitution = substitution, stateDisequalities = disequalities}]

neq :: (Eq symbol) => Term symbol -> Term symbol -> Goal symbol
neq left right = Goal \state ->
    case unify (stateSubstitution state) left right of
        Nothing -> [state]
        Just substitution
            | substitution == stateSubstitution state -> []
            | otherwise -> [state {stateDisequalities = (left, right) : stateDisequalities state}]

fresh :: (Term symbol -> Goal symbol) -> Goal symbol
fresh relation = Goal \state ->
    let variable = KVar (stateNextVariable state)
        nextState = state {stateNextVariable = stateNextVariable state + 1}
     in runGoal (relation variable) nextState

conj :: [Goal symbol] -> Goal symbol
conj = foldl andThen (Goal pure)
  where
    andThen (Goal first) (Goal next) = Goal (concatMap next . first)

disj :: [Goal symbol] -> Goal symbol
disj goals = Goal \state -> concatMap (\goal -> runGoal goal state) goals

delay :: (() -> Goal symbol) -> Goal symbol
delay buildGoal = Goal \state -> runGoal (buildGoal ()) state

checkDisequalities
    :: (Eq symbol)
    => Substitution symbol
    -> [(Term symbol, Term symbol)]
    -> Maybe [(Term symbol, Term symbol)]
checkDisequalities _ [] = Just []
checkDisequalities substitution ((left, right) : rest) =
    case unify substitution left right of
        Nothing -> checkDisequalities substitution rest
        Just candidate
            | candidate == substitution -> Nothing
            | otherwise -> ((left, right) :) <$> checkDisequalities substitution rest
