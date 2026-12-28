module Types.Glue.Lib.Types (types) where

import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Module (ModuleInfo, nativeModule)
import Types.Glue.Lib.Types.Describe (describe)
import Types.Glue.Lib.Types.Type (declare)
import Types.Glue.Lib.Types.Valid (valid)

types :: ModuleInfo Eval
types =
    nativeModule
        "types.glue.lib.types"
        [ ("type", Special declare)
        , ("describe", describe)
        , ("valid?", NativeFunc valid)
        ]
