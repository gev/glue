module Main where

import Control.Monad (unless)
import Logic.Prolog.Clause
import Logic.Prolog.Goal
import Logic.Prolog.Predicate
import Logic.Prolog.Program
import Logic.Prolog.Solver
import Logic.Prolog.Substitution
import Logic.Prolog.Term
import Logic.Prolog.Unification

main :: IO ()
main = do
    let check label ok = unless ok (fail label)
        a = atom "a"
        b = atom "b"
        t = var "tail"
        x = var "x"
        xs = closed [a, b]
        partial = open [a] t
        answers q gs = map (reify q) (solve (program []) gs)
    check "left tail" (answers t [equal partial xs] == [closed [b]])
    check "right tail" (answers t [equal xs partial] == [closed [b]])
    check "empty remainder" (answers t [equal partial (closed [a])] == [closed []])
    check "flatten" (answers partial [equal t (closed [b])] == [xs])
    check "two tails" (answers t [equal partial (open [a, b] x)] == [open [b] x])
    check "length" (unify [] xs (closed [a]) == Nothing)
    check "repeated" (unify [] xs (closed [x, x]) == Nothing)
    check "cycle" (unify [] t partial == Nothing)
    check "nested cycle" (null (answers t [equal x t, equal t (closed [struct "f" [x]])]))
    check "symbols" (atom "nil" /= closed [] && struct "cons" [a, b] /= xs)
    check "known partial" (answers x [Member x partial] == [a])
    check "bound tail" (answers x [equal t (closed [b]), Member x partial] == [a, b])
    check "reverse permutation" (answers x [Permute x xs] == [xs, closed [b, a]])
    check "unknown length" (null (answers x [Permute x partial]))
    let db = program [fact (predicate "head" [open [x] t, x])]
    check "fresh clauses" (length (solve db [call "head" [xs, a], call "head" [closed [b], b]]) == 1)
