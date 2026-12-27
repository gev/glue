{- | First-order terms in the relational-search kernel.

Symbols are supplied by the host domain; this type does not impose a domain
vocabulary or interpretation.
-}
module Logic.Kanren.Term (Term (..)) where

data Term symbol
    = KVar Int
    | KAtom symbol
    | KStruct symbol [Term symbol]
    deriving stock (Eq, Show)
