module Glue.Lib.Collections.Intersection where

import Data.HashSet qualified as HS
import Glue.Eval (Eval)
import Glue.IR (IR (..))
import Glue.Lib.Collections.Value (withSetOrVoid, wrapSet)

intersection :: IR Eval
intersection = NativeFunc intersectionImpl

intersectionImpl :: IR Eval -> Eval (IR Eval)
intersectionImpl elements = pure $ NativeFunc (intersectionWith elements)

intersectionWith :: IR Eval -> IR Eval -> Eval (IR Eval)
intersectionWith elements collection =
    withSetOrVoid elements $ \incoming ->
        withSetOrVoid collection $ \target ->
            pure $ wrapSet $ HS.intersection target incoming
