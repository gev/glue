module Types.Glue.Lib.Search (Mode (..), prepare, runSearch) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, unless, when)
import Data.List (nub, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval, eval)
import Glue.IR (IR (..))
import Glue.Lib.Types.Value
import Types.Search.Plan (plan)
import Types.Search.Query

data Mode = Manual | Planned

type Step = (Expr, Constraint)

runSearch :: Engine -> Query -> Eval Expr
runSearch engine q = List <$> traverse (materialize (columns q) (size q)) (engine q)

prepare :: Mode -> [Expr] -> Eval (Query, [Step])
prepare mode = \case
    constructor@(Symbol name) : forms -> do
        schema <- eval constructor >>= schemaOf
        fields <- case schema of
            Record props -> traverse domain (Map.toList props)
            _ -> failure "Expected a record type"
        n <- case fields of
            (_, options@(_ : _)) : _ -> pure (length options)
            _ -> failure "Expected a nonempty finite domain"
        let indices = zip (concatMap alternatives fields) [0..]
            order = [key | List [Symbol "permute", Symbol key] <- forms]
        unless (all ((== n) . length . snd) fields) $
            failure "All columns must have the same number of alternatives"
        let permutations = [List [Symbol "permute", Symbol key] | (key, _) <- fields]
            isPermute (List (Symbol "permute" : _)) = True
            isPermute _ = False
        inputs <- case mode of
            Manual -> do
                unless (sort order == map fst fields) $
                    failure "Expected one permute goal per field"
                pure forms
            Planned -> do
                when (any isPermute forms) $
                    failure "solve-planned inserts permute goals automatically"
                pure (forms <> permutations)
        goals <- traverse (constraint name n indices) inputs
        let steps = zip inputs goals
            ordered = case mode of
                Manual -> steps
                Planned -> plan n steps
        pure (Query n fields (map snd ordered), ordered)
    _ -> failure "Expected a record type and constraints"
  where
    domain (key, schema) = case candidates schema of
        Nothing -> failure (key <> " requires a finite enumeration")
        Just xs -> do
            values <- filterM (accepts schema) xs
            pure (key, values)
    alternatives (key, options) = [(key, option) | option <- options]

-- A finite upper bound suffices: accepts applies the remaining predicates.
candidates :: Schema -> Maybe [Expr]
candidates (Choices xs) = Just xs
candidates (Union a b) = nub <$> ((<>) <$> candidates a <*> candidates b)
candidates (Intersection a b) = candidates a <|> candidates b
candidates (Difference a _) = candidates a
candidates _ = Nothing

type Index = [((Text, Expr), Int)]

constraint :: Text -> Int -> Index -> Expr -> Eval Constraint
constraint name n indices = \case
    List [Symbol "permute", Symbol field] ->
        pure (Permute [i | ((key, _), i) <- indices, key == field])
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
    lookupCell (field, raw) = do
        value <- eval raw
        case lookup (field, value) indices of
            Just i -> pure i
            Nothing -> failure (name <> "." <> field <> " has no such alternative")

materialize :: [(Text, [Expr])] -> Int -> [Int] -> Eval Expr
materialize fields n positions = do
    columns <- build fields positions
    pure (List (map Object (transposeRows columns)))
  where
    build [] [] = pure []
    build ((key, options) : rest) xs = do
        let (column, more) = splitAt n xs
        unless (sort column == [1..n]) $
            failure ("Invalid permutation returned for " <> key)
        let values = map snd (sortOn fst (zip column options))
        ((key, values) :) <$> build rest more
    build [] _ = failure "Unexpected extra solver values"
    transposeRows = foldr insertColumn (replicate n Map.empty)
    insertColumn (key, values) = zipWith (Map.insert key) values
