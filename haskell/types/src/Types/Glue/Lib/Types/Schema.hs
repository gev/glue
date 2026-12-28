module Types.Glue.Lib.Types.Schema (Expr, Schema (..), Inspect (..), failure, schemaOf, nameOf, check) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (runtimeException)
import Glue.IR (IR (..), extractValue, hostValue)
type Expr = IR Eval

data Schema
    = Primitive Text
    | Choices Text [Text]
    | Record Text (Map Text Schema)

-- Constructors capture their schema so nested types follow lexical scope.
data Inspect = Inspect

failure :: Text -> Eval a
failure = throwError . runtimeException "type-error" . String

-- A private host token lets the binding recover a schema from a constructor.
schemaOf :: Expr -> Eval Schema
schemaOf (Special build) = do
    result <- build [NativeValue (hostValue Inspect)]
    case result of
        NativeValue value | Just schema <- extractValue @Schema value -> pure schema
        _ -> failure "Expected a type constructor"
schemaOf _ = failure "Expected a type constructor"

nameOf :: Schema -> Text
nameOf (Primitive name) = name
nameOf (Choices name _) = name
nameOf (Record name _) = name

check :: Text -> Schema -> Expr -> Either Text ()
check path schema value = case (schema, value) of
    (Primitive "Integer", Integer _) -> pure ()
    (Primitive "Number", Integer _) -> pure ()
    (Primitive "Number", Float _) -> pure ()
    (Primitive "Float", Float _) -> pure ()
    (Primitive "String", String _) -> pure ()
    (Primitive "Bool", Bool _) -> pure ()
    (Primitive "Symbol", Symbol _) -> pure ()
    (Choices _ options, Symbol s) | s `elem` options -> pure ()
    (Record _ fields, Object props) -> do
        case Map.lookupMin (Map.difference props fields) of
            Just (key, _) -> Left (path <> "." <> key <> " is unknown")
            Nothing -> pure ()
        Map.foldrWithKey (\key field rest -> checkField props key field >> rest) (pure ()) fields
    _ -> Left (path <> " expects " <> nameOf schema)
  where
    checkField props key field = case Map.lookup key props of
        Nothing -> Left (path <> "." <> key <> " is required")
        Just item -> check (path <> "." <> key) field item
