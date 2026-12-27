{- | SLD resolution for definite Horn programs.

SLD resolution constructs a proof by repeatedly reducing a selected goal.
The selected atomic goal is matched against a clause head; if they unify,
that goal is replaced by the clause body. The process succeeds when no goals
remain and fails when the selected goal has no usable clause.

This implementation selects goals left to right, tries clauses in program
order, and searches depth first with backtracking. The answer stream is lazy
but not fair: an infinite branch can prevent later answers from being
observed. It returns substitutions, not explicit proof trees.
-}
module Logic.Prolog.Solver (solve) where

import Data.List (permutations)
import Logic.Prolog.Clause (Clause (..))
import Logic.Prolog.Goal (Goal (..))
import Logic.Prolog.Predicate (Predicate (..))
import Logic.Prolog.Program (Program (..))
import Logic.Prolog.Substitution (Substitution, reify)
import Logic.Prolog.Term (Term (..), closed)
import Logic.Prolog.Unification (unify)
import Logic.Prolog.Variable (Variable (..))

{- | Ask whether the conjunction follows from the program, returning one
answer substitution for each successful derivation found by the search.
-}
solve :: (Eq symbol) => Program symbol -> [Goal symbol] -> [Substitution symbol]
solve programValue goals = resolve programValue goals [] 0

{- | Execute one SLD step. The first goal is selected; an equality goal
extends the current substitution directly, while a relation call creates
one search branch per clause in the program.
-}
resolve :: (Eq symbol) => Program symbol -> [Goal symbol] -> Substitution symbol -> Int -> [Substitution symbol]
resolve _ [] substitution _ = [substitution]
resolve programValue (goal : rest) substitution nextVariable =
    case goal of
        -- Equality does not consult the rule database; it refines the current
        -- candidate substitution before the remaining proof obligations.
        Unify left right ->
            case unify substitution left right of
                Nothing -> []
                Just substitution' -> resolve programValue rest substitution' nextVariable
        Member element values ->
            let candidates term = case reify term substitution of
                    Sequence xs _ -> xs
                    _ -> []
             in concatMap
                    (\candidate -> case unify substitution element candidate of
                        Nothing -> []
                        Just substitution' -> resolve programValue rest substitution' nextVariable)
                    (candidates values)
        Permute input output ->
            let unpack term = case reify term substitution of
                    Sequence xs Nothing -> Just xs
                    _ -> Nothing
                enumerate values target =
                    concatMap
                        (\values' -> case unify substitution target (closed values') of
                            Nothing -> []
                            Just substitution' -> resolve programValue rest substitution' nextVariable)
                        (permutations values)
             in case unpack input of
                    Just values -> enumerate values output
                    Nothing -> case unpack output of
                        Just values -> enumerate values input
                        Nothing -> []
        -- A relation call is a choice point: each clause is a possible proof
        -- branch. concatMap enumerates those branches in clause order.
        Call requested -> concatMap tryClause (programClauses programValue)
          where
            tryClause originalClause =
                -- Clause variables are universally quantified. Rename them
                -- for each use so separate invocations remain independent.
                let (freshClause, nextVariable') = freshenClause nextVariable originalClause
                 in case unifyPredicates substitution requested (clauseHead freshClause) of
                        Nothing -> []
                        Just substitution' ->
                            -- SLD resolution replaces the selected goal with
                            -- the clause body, followed by the remaining goals.
                            resolve
                                programValue
                                (clauseBody freshClause <> rest)
                                substitution'
                                nextVariable'

{- | Match relation calls. Predicate symbols and arities must agree; then
their arguments are unified pairwise to obtain the branch substitution.
-}
unifyPredicates :: (Eq symbol) => Substitution symbol -> Predicate symbol -> Predicate symbol -> Maybe (Substitution symbol)
unifyPredicates substitution (Predicate leftName leftArgs) (Predicate rightName rightArgs)
    | leftName /= rightName = Nothing
    | length leftArgs /= length rightArgs = Nothing
    | otherwise = unifyPairs substitution (zip leftArgs rightArgs)

{- | Treat several term equations as a conjunction, carrying each resulting
substitution into the next equation.
-}
unifyPairs :: (Eq symbol) => Substitution symbol -> [(Term symbol, Term symbol)] -> Maybe (Substitution symbol)
unifyPairs = foldl step . Just
  where
    step Nothing _ = Nothing
    step (Just substitution) (left, right) = unify substitution left right

{- | Rename all variables in a clause to a fresh namespace before using it.
This is standardizing apart: every use of a universally quantified rule
gets its own independent variable identities.
-}
freshenClause :: Int -> Clause symbol -> (Clause symbol, Int)
freshenClause nextVariable (Clause headPredicate body) =
    -- One renaming environment covers the head and body, preserving repeated
    -- occurrences of each original variable throughout the clause.
    let (headPredicate', variables, afterHead) = freshenPredicate [] nextVariable headPredicate
        (body', _, afterBody) = freshenGoals variables afterHead body
     in (Clause headPredicate' body', afterBody)

{- | Freshen every goal in the clause body while threading one renaming table,
so repeated variables remain shared across different premises.
-}
freshenGoals :: [(Variable, Variable)] -> Int -> [Goal symbol] -> ([Goal symbol], [(Variable, Variable)], Int)
freshenGoals variables nextVariable [] = ([], variables, nextVariable)
freshenGoals variables nextVariable (goal : rest) =
    let (goal', variables', nextVariable') = freshenGoal variables nextVariable goal
        (rest', variables'', nextVariable'') = freshenGoals variables' nextVariable' rest
     in (goal' : rest', variables'', nextVariable'')

-- | Freshen either a relation call or both sides of an equality goal.
freshenGoal :: [(Variable, Variable)] -> Int -> Goal symbol -> (Goal symbol, [(Variable, Variable)], Int)
freshenGoal variables nextVariable goal =
    case goal of
        Call predicateValue ->
            let (predicateValue', variables', nextVariable') = freshenPredicate variables nextVariable predicateValue
             in (Call predicateValue', variables', nextVariable')
        Member element values ->
            let (element', variables', nextVariable') = freshenTerm variables nextVariable element
                (values', variables'', nextVariable'') = freshenTerm variables' nextVariable' values
             in (Member element' values', variables'', nextVariable'')
        Permute input output ->
            let (input', variables', nextVariable') = freshenTerm variables nextVariable input
                (output', variables'', nextVariable'') = freshenTerm variables' nextVariable' output
             in (Permute input' output', variables'', nextVariable'')
        Unify left right ->
            let (left', variables', nextVariable') = freshenTerm variables nextVariable left
                (right', variables'', nextVariable'') = freshenTerm variables' nextVariable' right
             in (Unify left' right', variables'', nextVariable'')

-- | Freshen a predicate's arguments while retaining its relation symbol.
freshenPredicate :: [(Variable, Variable)] -> Int -> Predicate symbol -> (Predicate symbol, [(Variable, Variable)], Int)
freshenPredicate variables nextVariable (Predicate name arguments) =
    let (arguments', variables', nextVariable') = freshenTerms variables nextVariable arguments
     in (Predicate name arguments', variables', nextVariable')

{- | Freshen a sequence of terms in order, preserving one variable-renaming
table across the entire sequence.
-}
freshenTerms :: [(Variable, Variable)] -> Int -> [Term symbol] -> ([Term symbol], [(Variable, Variable)], Int)
freshenTerms variables nextVariable [] = ([], variables, nextVariable)
freshenTerms variables nextVariable (term : rest) =
    let (term', variables', nextVariable') = freshenTerm variables nextVariable term
        (rest', variables'', nextVariable'') = freshenTerms variables' nextVariable' rest
     in (term' : rest', variables'', nextVariable'')

{- | Replace one named variable consistently, recursively traversing any
compound term. Non-variable leaves carry no variable identity to rename.
-}
freshenTerm :: [(Variable, Variable)] -> Int -> Term symbol -> (Term symbol, [(Variable, Variable)], Int)
freshenTerm variables nextVariable term =
    case term of
        Var oldVariable ->
            case lookup oldVariable variables of
                Just newVariable -> (Var newVariable, variables, nextVariable)
                Nothing ->
                    -- Keep a single fresh identity for every occurrence of
                    -- the same variable within this clause invocation.
                    let newVariable = FreshVariable nextVariable
                     in (Var newVariable, (oldVariable, newVariable) : variables, nextVariable + 1)
        Atom _ -> (term, variables, nextVariable)
        Struct name arguments ->
            let (arguments', variables', nextVariable') = freshenTerms variables nextVariable arguments
             in (Struct name arguments', variables', nextVariable')
        Sequence xs t ->
            let (xs', vars, next) = freshenTerms variables nextVariable xs
             in case t of
                    Nothing -> (closed xs', vars, next)
                    Just tailTerm ->
                        let (t', vars', next') = freshenTerm vars next tailTerm
                         in (Sequence xs' (Just t'), vars', next')
