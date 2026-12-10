module Glue.Lib.Data (dataModule) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Glue.Lib.Data.At qualified as At
import Glue.Lib.Data.Contains qualified as Contains
import Glue.Lib.Data.Empty qualified as Empty
import Glue.Lib.Data.Exists qualified as Exists
import Glue.Lib.Data.Get qualified as Get
import Glue.Lib.Data.Merge qualified as Merge
import Glue.Lib.Data.Remove qualified as Remove
import Glue.Lib.Data.Size qualified as Size

dataModule :: ModuleInfo Eval
dataModule =
    nativeModule "ffi.data"
        [ ("at", At.at)
        , ("@", At.at)
        , ("contains?", Contains.contains)
        , ("empty?", Empty.empty)
        , ("exists?", Exists.exists)
        , ("get", Get.get)
        , ("merge", Merge.merge)
        , ("remove", Remove.remove)
        , ("size", Size.size)
        ]
