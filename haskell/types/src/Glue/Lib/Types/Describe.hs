module Glue.Lib.Types.Describe (describe, describeImpl, withDescription) where

import Data.Map.Strict qualified as Map
import Glue.Eval (Eval)
import Glue.IR (IR (..), Value (..), hostValueWithProps)
import Glue.Lib.Types.Value

-- Keep declaration syntax for inspection. Consumers still extract the same
-- resolved Schema, even if a field's type name is rebound later.
withDescription :: Schema -> Expr -> Expr
withDescription schema description =
    NativeValue (hostValueWithProps schema (Map.singleton "description" (pure description)))

describe :: Expr
describe = NativeFunc describeImpl

describeImpl :: Expr -> Eval Expr
describeImpl value = do
    schema <- schemaOf value
    case value of
        NativeValue v | Just get <- Map.lookup "description" v.getters -> get
        _ -> pure (render schema)

render :: Schema -> Expr
render = \case
    Scalar SInteger -> Symbol "Integer"
    Scalar SFloat -> Symbol "Float"
    Scalar SString -> Symbol "String"
    Scalar SBool -> Symbol "Bool"
    Scalar SSymbol -> Symbol "Symbol"
    Choices [Void] -> Symbol "Void"
    Choices xs -> List xs
    Record fields -> Object (Map.map render fields)
    ListOf element -> List [Symbol "List", render element]
    Constant True -> Symbol "Any"
    Constant False -> Symbol "Never"
    AnyObject -> Symbol "Object"
    Predicate{} -> Symbol "predicate"
    Union (Scalar SInteger) (Scalar SFloat) -> Symbol "Number"
    Union a b -> operation "union" a b
    Intersection a b -> operation "intersection" a b
    Difference a b -> operation "difference" a b
  where
    operation name a b = List [Symbol name, render a, render b]
