module Glue.Lib.SQL.Fragment (
    Fragment (..), identifier, parameter, parens, separate, inline,
) where

import Control.Monad (unless, when)
import Data.List (intersperse)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Error (failure)
import Glue.Lib.Types.Value (Expr)

-- Concatenation preserves SQLite's positional binding order, even when
-- SELECT is compiled after FROM, or a subquery already has parameters.
data Fragment = Fragment {sqlText :: Text, parameters :: [Expr]}
    deriving stock (Eq, Show)

instance Semigroup Fragment where
    Fragment a xs <> Fragment b ys = Fragment (a <> b) (xs <> ys)

instance Monoid Fragment where
    mempty = Fragment "" []

instance IsString Fragment where
    fromString s = Fragment (Text.pack s) []

identifier :: Text -> Fragment
identifier name = Fragment ("\"" <> Text.replace "\"" "\"\"" name <> "\"") []

parameter :: Expr -> Fragment
parameter x = Fragment "?" [x]

parens :: Fragment -> Fragment
parens f = "(" <> f <> ")"

separate :: Fragment -> [Fragment] -> Fragment
separate sep = mconcat . intersperse sep

-- SQLite forbids bind parameters in CHECK constraints. Only inline fragments
-- produced by the compiler, whose placeholders are bare question marks.
inline :: Fragment -> Eval Fragment
inline (Fragment sql values) = do
    when (Text.any (== '\0') sql) do
        failure "NUL in SQL fragment"
    chunks <- substitute sql values
    pure (Fragment (Text.concat chunks) [])

substitute :: Text -> [Expr] -> Eval [Text]
substitute sql values = do
    let (prefix, suffix) = Text.break (\c -> c == '?' || c == '"' || c == '\'') sql
    case Text.uncons suffix of
        Nothing -> do
            unless (null values) do
                failure "Too many SQL parameters"
            pure [prefix]
        Just ('?', rest) -> case values of
            [] -> failure "Missing SQL parameter"
            x : xs -> do
                value <- sqlLiteral x
                chunks <- substitute rest xs
                pure (prefix : value : chunks)
        Just (quote, rest) -> do
            -- A doubled delimiter closes one quoted span and starts the next.
            let (body, end) = Text.break (== quote) rest
            when (Text.null end) do
                failure "Unterminated SQL quote"
            chunks <- substitute (Text.drop 1 end) values
            pure (prefix : Text.cons quote (Text.snoc body quote) : chunks)

sqlLiteral :: Expr -> Eval Text
sqlLiteral = \case
    Integer n -> pure (Text.pack (show n))
    Float x -> do
        when (isNaN x || isInfinite x) do
            failure "Expected a finite SQL number"
        pure (Text.pack (show x))
    String s -> quoted s
    Symbol s -> quoted s
    Bool b -> pure (if b then "1" else "0")
    Void -> pure "NULL"
    _ -> failure "Expected a scalar SQL literal"
  where
    quoted s = do
        when (Text.any (== '\0') s) do
            failure "NUL in SQL literal"
        pure ("'" <> Text.replace "'" "''" s <> "'")
