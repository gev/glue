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
type Domain = (Text, [Expr])
type Index = [((Text, Expr), Int)]

runSearch :: Engine -> Query -> Eval Expr
runSearch engine query = List <$> traverse (materialize query) (engine query)

prepare :: Mode -> [Expr] -> Eval (Query, [Step])
prepare mode = \case
    constructor@(Symbol name) : forms -> do
        fields <- readDomains constructor
        n <- domainSize fields
        inputs <- permutationGoals mode (map fst fields) forms
        let indices = indexAlternatives fields
        goals <- traverse (constraint name n indices) inputs
        let steps = zip inputs goals
            ordered = case mode of
                Manual -> steps
                Planned -> plan n steps
        pure (Query n fields (map snd ordered), ordered)
    _ -> failure "Expected a record type and constraints"

readDomains :: Expr -> Eval [Domain]
readDomains constructor = eval constructor >>= schemaOf >>= \case
    Record fields -> traverse domain (Map.toList fields)
    _ -> failure "Expected a record type"
  where
    domain (key, schema) = case candidates schema of
        Nothing -> failure (key <> " requires a finite enumeration")
        Just options -> do
            values <- filterM (accepts schema) options
            pure (key, values)

domainSize :: [Domain] -> Eval Int
domainSize fields@((_, options) : _) | not (null options) = do
    let n = length options
        sameSize (_, values) = length values == n
    unless (all sameSize fields) do
        failure "All columns must have the same number of alternatives"
    pure n
domainSize _ = failure "Expected a nonempty finite domain"

indexAlternatives :: [Domain] -> Index
indexAlternatives fields = zip alternatives [0..]
  where
    alternatives = [(key, value) | (key, options) <- fields, value <- options]

permutationGoals :: Mode -> [Text] -> [Expr] -> Eval [Expr]
permutationGoals Manual names forms = do
    let declared = [key | List [Symbol "permute", Symbol key] <- forms]
    unless (sort declared == names) do
        failure "Expected one permute goal per field"
    pure forms
permutationGoals Planned names forms = do
    when (any isPermute forms) do
        failure "solve-planned inserts permute goals automatically"
    pure (forms <> map permute names)
  where
    permute key = List [Symbol "permute", Symbol key]
    isPermute = \case
        List (Symbol "permute" : _) -> True
        _ -> False

-- A finite upper bound suffices. The accepts check applies any remaining predicates.
candidates :: Schema -> Maybe [Expr]
candidates = \case
    Choices xs -> Just xs
    Union a b -> do
        left <- candidates a
        right <- candidates b
        pure (nub (left <> right))
    Intersection a b -> candidates a <|> candidates b
    Difference a _ -> candidates a
    _ -> Nothing

constraint :: Text -> Int -> Index -> Expr -> Eval Constraint
constraint name n indices = \case
    List [Symbol "permute", Symbol field] ->
        pure (Permute [i | ((key, _), i) <- indices, key == field])
    List [Symbol "at", Integer i, item] | i >= 1 && i <= n ->
        atPositions [i] item
    List [Symbol "offset", distance, left, right] -> do
        offsets <- readOffsets distance
        leftIds <- patternIds left
        rightIds <- patternIds right
        let rows = offsetRows n offsets leftIds rightIds
        pure (Table (leftIds <> rightIds) rows)
    item -> atPositions [1..n] item
  where
    atPositions positions item = do
        ids <- patternIds item
        pure (Table ids (map (replicate (length ids)) positions))

    patternIds (List [Symbol tag, Object props]) | tag == name =
        traverse lookupCell (Map.toList props)
    patternIds _ = failure ("Expected a partial " <> name <> " record")

    lookupCell (field, raw) = do
        value <- eval raw
        case lookup (field, value) indices of
            Just i -> pure i
            Nothing -> failure (name <> "." <> field <> " has no such alternative")

readOffsets :: Expr -> Eval [Int]
readOffsets = \case
    Integer d -> pure [d]
    List ds@(_ : _) -> traverse integer ds
    _ -> failure "Expected an offset or a list of offsets"
  where
    integer (Integer d) = pure d
    integer _ = failure "Expected an integer offset"

offsetRows :: Int -> [Int] -> [Int] -> [Int] -> [[Int]]
offsetRows n offsets left right =
    [ replicate (length left) i <> replicate (length right) j
    | i <- [1..n]
    , j <- [1..n]
    , j - i `elem` offsets
    ]

materialize :: Query -> [Int] -> Eval Expr
materialize query positions = do
    resultColumns <- build query.columns positions
    let emptyRows = replicate query.size Map.empty
        rows = foldr insertColumn emptyRows resultColumns
    pure (List (map Object rows))
  where
    build [] [] = pure []
    build [] _ = failure "Unexpected extra solver values"
    build ((key, options) : rest) xs = do
        let (column, more) = splitAt query.size xs
        unless (sort column == [1..query.size]) do
            failure ("Invalid permutation returned for " <> key)
        let values = map snd (sortOn fst (zip column options))
        remaining <- build rest more
        pure ((key, values) : remaining)

    insertColumn (key, values) = zipWith (Map.insert key) values
