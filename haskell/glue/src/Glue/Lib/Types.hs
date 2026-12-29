module Glue.Lib.Types where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Complement qualified as Complement
import Glue.Lib.Types.Construct qualified as Construct
import Glue.Lib.Types.Difference qualified as Difference
import Glue.Lib.Types.Intersection qualified as Intersection
import Glue.Lib.Types.List qualified as List
import Glue.Lib.Types.Match qualified as Match
import Glue.Lib.Types.Type qualified as Type
import Glue.Lib.Types.Union qualified as Union
import Glue.Lib.Types.Valid qualified as Valid
import Glue.Lib.Types.Value (Schema (Predicate, Union), wrap)
import Glue.Module (ModuleInfo, nativeModule)

types :: ModuleInfo Eval
types =
    nativeModule
        "types"
        [ ("type", Type.declare)
        , ("valid?", Valid.valid)
        , ("construct", Construct.construct)
        , ("match", Match.match)
        , ("union", Union.union)
        , ("intersection", Intersection.intersection)
        , ("difference", Difference.difference)
        , ("complement", Complement.complement)
        , ("Any", wrap (Predicate (const (pure True))))
        , ("Never", wrap (Predicate (const (pure False))))
        , ("Void", primitive (\case Void -> True; _ -> False))
        , ("Integer", wrap integer)
        , ("Float", wrap floating)
        , ("Number", wrap (Union integer floating))
        , ("String", primitive (\case String{} -> True; _ -> False))
        , ("Bool", primitive (\case Bool{} -> True; _ -> False))
        , ("Symbol", primitive (\case Symbol{} -> True; _ -> False))
        , ("List", List.list)
        , ("Object", primitive (\case Object{} -> True; _ -> False))
        ]
  where
    integer = predicate (\case Integer{} -> True; _ -> False)
    floating = predicate (\case Float{} -> True; _ -> False)
    primitive = wrap . predicate
    predicate check = Predicate (pure . check)
