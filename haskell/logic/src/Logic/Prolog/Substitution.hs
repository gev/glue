{- | A substitution is a finite partial assignment from logical variables to
terms.

It records what a proof has learned about unknowns. For example, after
unifying @pair(X, a)@ with @pair(b, Y)@, a substitution can express @X = b@
and @Y = a@. Bindings are accumulated as resolution proceeds and need not be
fully expanded when stored; reification follows chains and descends into
compound terms to produce the instantiated answer.
-}
module Logic.Prolog.Substitution (
    Substitution,
    applySubstitution,
    reify,
)
where

import Logic.Prolog.Term (Term (..), Variable, closed, open)

{- | Association-list representation of a finite logical substitution.
Repeated bindings may form chains; the first matching binding is followed
recursively when a term is interpreted under the substitution.
-}
type Substitution symbol = [(Variable, Term symbol)]

{- | Interpret a term after applying everything currently known about its
variables. The operation recursively instantiates nested structures.
-}
applySubstitution :: Substitution symbol -> Term symbol -> Term symbol
applySubstitution substitution term =
    case walk substitution term of
        Struct name arguments -> Struct name (map (applySubstitution substitution) arguments)
        Sequence xs t ->
            let values = map (applySubstitution substitution) xs
             in maybe (closed values) (open values . applySubstitution substitution) t
        resolved -> resolved

{- | Read an answer by applying its substitution to a query term. Unbound
variables remain variables, representing information the proof did not
determine.
-}
reify :: Term symbol -> Substitution symbol -> Term symbol
reify = flip applySubstitution

{- | Dereference only the outermost variable, following alias chains such as
@X -> Y -> a@. Unification uses this before deciding which term cases apply.
-}
walk :: Substitution symbol -> Term symbol -> Term symbol
walk substitution term =
    case term of
        Var variable ->
            case lookup variable substitution of
                Nothing -> term
                Just replacement -> walk substitution replacement
        _ -> term
