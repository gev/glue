module Glue.Lib.SQL.Fragment where

import Data.List (intersperse)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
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
