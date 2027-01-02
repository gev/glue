module Glue.Lib.Types where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Complement qualified as Complement
import Glue.Lib.Types.Construct qualified as Construct
import Glue.Lib.Types.Describe qualified as Describe
import Glue.Lib.Types.Difference qualified as Difference
import Glue.Lib.Types.Intersection qualified as Intersection
import Glue.Lib.Types.List qualified as List
import Glue.Lib.Types.Match qualified as Match
import Glue.Lib.Types.Type qualified as Type
import Glue.Lib.Types.Union qualified as Union
import Glue.Lib.Types.Valid qualified as Valid
import Glue.Lib.Types.Value (Scalar (..), Schema (Choices, Predicate, Scalar, Union), wrap)
import Glue.Module (ModuleInfo, nativeModule)

types :: ModuleInfo Eval
types =
    nativeModule
        "types"
        [ ("type", Type.declare)
        , ("valid?", Valid.valid)
        , ("construct", Construct.construct)
        , ("describe", Describe.describe)
        , ("match", Match.match)
        , ("union", Union.union)
        , ("intersection", Intersection.intersection)
        , ("difference", Difference.difference)
        , ("complement", Complement.complement)
        , primitive "Any" (const True)
        , primitive "Never" (const False)
        , ("Void", wrap (Choices [Void]))
        , ("Integer", wrap integer)
        , ("Float", wrap floating)
        , ("Number", wrap (Union integer floating))
        , ("String", wrap (Scalar SString))
        , ("Bool", wrap (Scalar SBool))
        , ("Symbol", wrap (Scalar SSymbol))
        , ("List", List.list)
        , primitive "Object" \case
            Object{} -> True
            _ -> False
        ]
  where
    integer = Scalar SInteger
    floating = Scalar SFloat
    primitive name check = (name, Describe.withDescription (Predicate (pure . check)) (Symbol name))
