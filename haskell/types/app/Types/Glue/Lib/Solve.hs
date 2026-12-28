module Types.Glue.Lib.Solve (solve) where

import Control.Monad (unless)
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..))
import Types.Glue.Lib.Types.Schema
import Types.Search.Query

solve :: Engine -> Expr
solve engine = Special $ \case
    constructor@(Symbol name) : forms -> do
        schema <- eval constructor >>= schemaOf
        fields <- case schema of
            Record _ props -> traverse domain (Map.toList props)
            _ -> failure "Expected a record type"
        n <- case fields of
            (_, options@(_ : _)) : _ -> pure (length options)
            _ -> failure "Expected a nonempty finite domain"
        let indices = Map.fromList (zip (concatMap alternatives fields) [0..])
            order = [key | List [Symbol "permute", Symbol key] <- forms]
        unless (all ((== n) . length . snd) fields) $
            failure "All columns must have the same number of alternatives"
        unless (sort order == map fst fields) $
            failure "Expected one permute goal per field"
        goals <- traverse (constraint name n indices) forms
        List <$> traverse (materialize fields n) (engine (Query n fields goals))
    _ -> failure "Expected a record type and constraints"
  where
    domain (key, Choices _ values) = pure (key, values)
    domain (key, _) = failure (key <> " requires a finite enumeration")
    alternatives (key, options) = [(key, option) | option <- options]

type Index = Map.Map (Text, Text) Int

constraint :: Text -> Int -> Index -> Expr -> Eval Constraint
constraint name n indices = \case
    List [Symbol "permute", Symbol field] ->
        pure (Permute [i | ((key, _), i) <- Map.toList indices, key == field])
    List [Symbol "at", Integer i, item] | i >= 1 && i <= n -> do
        ids <- patternIds item
        pure (Table ids [replicate (length ids) i])
    List [Symbol "offset", distance, left, right] -> do
        offsets <- case distance of
            Integer d -> pure [d]
            List ds@(_ : _) -> traverse integer ds
            _ -> failure "Expected an offset or a list of offsets"
        a <- patternIds left
        b <- patternIds right
        pure $ Table (a <> b)
            [replicate (length a) i <> replicate (length b) j
            | i <- [1..n], j <- [1..n], j - i `elem` offsets]
    item -> do
        ids <- patternIds item
        pure (Table ids [replicate (length ids) i | i <- [1..n]])
  where
    integer (Integer d) = pure d
    integer _ = failure "Expected an integer offset"
    patternIds (List [Symbol tag, Object props]) | tag == name =
        traverse lookupCell (Map.toList props)
    patternIds _ = failure ("Expected a partial " <> name <> " record")
    lookupCell (field, Symbol value) = case Map.lookup (field, value) indices of
        Just i -> pure i
        Nothing -> failure (name <> "." <> field <> " has no alternative " <> value)
    lookupCell _ = failure "Expected an enumeration literal"

materialize :: [(Text, [Text])] -> Int -> [Int] -> Eval Expr
materialize fields n positions = do
    columns <- build fields positions
    pure (List (map Object (transposeRows columns)))
  where
    build [] [] = pure []
    build ((key, options) : rest) xs = do
        let (column, more) = splitAt n xs
        unless (sort column == [1..n]) $
            failure ("Invalid permutation returned for " <> key)
        let values = map (Symbol . snd) (sortOn fst (zip column options))
        ((key, values) :) <$> build rest more
    build [] _ = failure "Unexpected extra solver values"
    transposeRows = foldr insertColumn (replicate n Map.empty)
    insertColumn (key, values) = zipWith (Map.insert key) values
