{- | Run a relational goal and reify its answers.

Search currently explores a depth-first list of states. It is intentionally
not a fair miniKanren scheduler, so an infinite branch can starve later ones.
-}
module Logic.Kanren.Search (runKanren) where

import Logic.Kanren.Goal (Goal (..))
import Logic.Kanren.State (State (..))
import Logic.Kanren.Substitution (reify)
import Logic.Kanren.Term (Term (..))

runKanren :: (Eq symbol) => Int -> (Term symbol -> Goal symbol) -> [Term symbol]
runKanren answerLimit query
    | answerLimit <= 0 = []
    | otherwise =
        let queryVariable = KVar 0
            initialState = State 1 [] []
            answers = runGoal (query queryVariable) initialState
         in map (\state -> reify (stateSubstitution state) queryVariable) (take answerLimit answers)
