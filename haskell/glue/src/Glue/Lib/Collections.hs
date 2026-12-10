module Glue.Lib.Collections where

import Glue.Eval (Eval)
import Glue.Lib.Collections.Add qualified as Add
import Glue.Lib.Collections.Clear qualified as Clear
import Glue.Lib.Collections.Difference qualified as Difference
import Glue.Lib.Collections.Elements qualified as Elements
import Glue.Lib.Collections.EmptyMap qualified as EmptyMap
import Glue.Lib.Collections.EmptySet qualified as EmptySet
import Glue.Lib.Collections.Entries qualified as Entries
import Glue.Lib.Collections.Intersection qualified as Intersection
import Glue.Lib.Collections.Keys qualified as Keys
import Glue.Lib.Collections.MapFromList qualified as MapFromList
import Glue.Lib.Collections.Put qualified as Put
import Glue.Lib.Collections.SetFromList qualified as SetFromList
import Glue.Lib.Collections.Subset qualified as Subset
import Glue.Lib.Collections.Union qualified as Union
import Glue.Lib.Collections.Values qualified as Values
import Glue.Module (ModuleInfo, nativeModule)

collections :: ModuleInfo Eval
collections =
    nativeModule
        "ffi.collections"
        [ ("empty-set", EmptySet.emptySet)
        , ("set-from-list", SetFromList.setFromList)
        , ("empty-map", EmptyMap.emptyMap)
        , ("map-from-list", MapFromList.mapFromList)
        , ("clear", Clear.clear)
        , ("put", Put.put)
        , ("keys", Keys.keys)
        , ("values", Values.values)
        , ("entries", Entries.entries)
        , ("add", Add.add)
        , ("elements", Elements.elements)
        , ("union", Union.union)
        , ("intersection", Intersection.intersection)
        , ("difference", Difference.difference)
        , ("subset?", Subset.subset)
        ]
