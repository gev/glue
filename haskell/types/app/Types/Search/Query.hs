module Types.Search.Query (Query (..), Constraint (..), Engine) where

import Glue.Lib.Types.Value (Expr)
import Data.Text (Text)

-- Each variable denotes the row occupied by one alternative of a field.
-- A table lists allowed tuples for its variables in the same order.
data Constraint = Permute [Int] | Table [Int] [[Int]]

data Query = Query
    { size :: Int
    , columns :: [(Text, [Expr])]
    , constraints :: [Constraint]
    }

type Engine = Query -> [[Int]]
