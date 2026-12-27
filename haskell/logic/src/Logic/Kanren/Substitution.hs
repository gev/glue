{- | Finite substitutions and recursive term reification.

The association list records variable bindings. 'reify' follows those
bindings through compound terms while leaving unresolved variables intact.
-}
module Logic.Kanren.Substitution
    ( Substitution
    , reify
    , walk
    , occurs
    )
where

import Logic.Kanren.Term (Term (..))

type Substitution symbol = [(Int, Term symbol)]

reify :: Substitution symbol -> Term symbol -> Term symbol
reify substitution term =
    case walk substitution term of
        KStruct name arguments -> KStruct name (map (reify substitution) arguments)
        resolved -> resolved

walk :: Substitution symbol -> Term symbol -> Term symbol
walk substitution term =
    case term of
        KVar variable -> maybe term (walk substitution) (lookup variable substitution)
        _ -> term

occurs :: Substitution symbol -> Int -> Term symbol -> Bool
occurs substitution variable term =
    case walk substitution term of
        KVar other -> variable == other
        KAtom _ -> False
        KStruct _ arguments -> any (occurs substitution variable) arguments
