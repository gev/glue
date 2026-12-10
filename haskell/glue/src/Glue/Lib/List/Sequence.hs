module Glue.Lib.List.Sequence (asList, characters, joinCharacters) where

import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (..))

characters :: Text -> [IR m]
characters = map (String . T.singleton) . T.unpack

asList :: IR m -> IR m
asList (String text) = List (characters text)
asList value = value

joinCharacters :: [IR m] -> IR m
joinCharacters chars = String $ T.concat [c | String c <- chars]
