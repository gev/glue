module Types.Glue.Lib.Types.Describe (describe) where

import Data.Map.Strict qualified as Map
import Glue.IR (IR (..))
import Types.Glue.Lib.Types.Schema

describe :: Expr
describe = NativeFunc (fmap render . schemaOf)

render :: Schema -> Expr
render (Choices _ options) = List (map Symbol options)
render (Record _ fields) = Object (Map.map (Symbol . nameOf) fields)
render (Primitive name) = Symbol name
