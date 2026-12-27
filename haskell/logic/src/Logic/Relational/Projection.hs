{- | Query answer shapes for the backend-independent relational language.

A projection can be a flat set of named variables or a nested structure that
preserves list shape in the returned answer.
-}
module Logic.Relational.Projection
    ( Projection (..)
    , projectionVariables
    , projectionIsFlat
    )
where

import Logic.Relational.Term (TermRef (..))

data Projection
    = ProjectionTerm TermRef
    | ProjectionList [Projection]
    deriving stock (Eq, Show)

projectionVariables :: Projection -> [TermRef]
projectionVariables = \case
    ProjectionTerm variable -> [variable]
    ProjectionList values -> concatMap projectionVariables values

projectionIsFlat :: Projection -> Bool
projectionIsFlat (ProjectionList values) = all isVariable values
  where
    isVariable ProjectionTerm{} = True
    isVariable ProjectionList{} = False
projectionIsFlat _ = False
