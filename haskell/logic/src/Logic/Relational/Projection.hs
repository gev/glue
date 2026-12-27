-- | Named answer fields may contain variables, lists or nested objects.
module Logic.Relational.Projection
    ( Projection (..)
    , projectionVariables
    , projectionIsFlat
    )
where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Logic.Relational.Term (TermRef (..))

data Projection
    = ProjectionTerm TermRef
    | ProjectionList [Projection]
    | ProjectionObject (Map Text Projection)
    deriving stock (Eq, Show)

projectionVariables :: Projection -> [TermRef]
projectionVariables = \case
    ProjectionTerm variable -> [variable]
    ProjectionList values -> concatMap projectionVariables values
    ProjectionObject fields -> concatMap projectionVariables fields

projectionIsFlat :: Projection -> Bool
projectionIsFlat (ProjectionList values) = all isVariable values
  where
    isVariable ProjectionTerm{} = True
    isVariable _ = False
projectionIsFlat _ = False
