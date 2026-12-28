module Types.Search.Prolog (prolog) where

import Logic.Prolog.Goal qualified as P
import Logic.Prolog.Program (Program (..))
import Logic.Prolog.Solver (solve)
import Logic.Prolog.Substitution (reify)
import Logic.Prolog.Term (Term (..), closed, var)
import Types.Search.Query

prolog :: Engine
prolog (Query n fields goals) = do
    answer <- solve (Program []) (map compile goals)
    traverse (\i -> readCell (reify (variable i) answer)) [0 .. n * length fields - 1]
  where
    variable = var . show
    compile (Permute ids) = P.Permute (closed (map Atom [1..n])) (closed (map variable ids))
    compile (Table ids rows) = P.Member (closed (map variable ids)) (closed (map (closed . map Atom) rows))
    readCell (Atom i) = [i]
    readCell _ = []
