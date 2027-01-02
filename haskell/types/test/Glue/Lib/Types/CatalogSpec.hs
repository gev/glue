module Glue.Lib.Types.CatalogSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.IO qualified as Text
import Glue.Compile (compile)
import Glue.Eval (eval, runEvalSimple)
import Glue.Eval.Error (EvalError (..))
import Glue.Eval.Exception (RuntimeException (..))
import Glue.IR (IR (..))
import Glue.Lib.Builtin (builtin)
import Glue.Lib.Types (types)
import Glue.Lib.Types.Value (Expr)
import Glue.Module (envFromModules)
import Glue.Parse (parseGlue)
import Paths_types (getDataFileName)
import Test.Hspec

spec :: Spec
spec = describe "Glue type catalog" do
    it "describes the fields and alternatives and constructs all five houses in order" do
        source <- getDataFileName "catalog.glue" >>= Text.readFile
        let house position color drink = Object $ Map.fromList
                [("position", Integer position), ("color", Symbol color), ("drink", Symbol drink)]
            houses = List
                [ house 1 "yellow" "water"
                , house 2 "blue" "tea"
                , house 3 "red" "milk"
                , house 4 "green" "coffee"
                , house 5 "white" "beer"
                ]
            fields = Object $ Map.fromList
                [("position", Symbol "Integer"), ("color", Symbol "Color"), ("drink", Symbol "Drink")]
            colors = List (map Symbol ["red", "green", "white", "yellow", "blue"])
        check source $ Right $ Object $ Map.fromList [("fields", fields), ("colors", colors), ("rows", houses)]
    it "constructs an alternative and recognizes a nonmember" do
        check "(do (type Color 'red 'blue) (list (construct Color 'red) (valid? Color 'green)))"
            (Right (List [Symbol "red", Bool False]))
    it "retains the declared names of numeric fields" do
        check "(do (type Point (:x Number :y Number)) (describe Point))"
            (Right (Object (Map.fromList [("x", Symbol "Number"), ("y", Symbol "Number")])))
    it "keeps the original declaration through a type alias" do
        check "(do (type Id Integer) (type User (:id Id)) (type Customer User) (describe Customer))"
            (Right (Object (Map.singleton "id" (Symbol "Id"))))
    it "keeps a record's original field type when its name is rebound" do
        check "(do (type Color 'red 'blue) (type House (:color Color)) \
            \(type Color 'green 'yellow) (def c 'blue) (construct House (:color c)))"
            (Right (Object (Map.singleton "color" (Symbol "blue"))))
    it "reads a field of a nested constructed record" do
        check "(do (type Point (:x Number :y Number)) (type Segment (:start Point :end Point)) \
            \(def s (construct Segment (:start (construct Point (:x 1 :y 2)) :end (construct Point (:x 3 :y 4))))) \
            \s.start.x)"
            (Right (Integer 1))
    it "distinguishes integer and floating-point fields" do
        check "(do (type Point (:x Integer)) (list (valid? Point (:x 42)) (valid? Point (:x 1.5))))"
            (Right (List [Bool True, Bool False]))
    it "rejects duplicate symbols and unresolved field types" do
        check "(type Color 'red 'red)" (Left "type-error")
        check "(type Bad (:x Unknown))" (Left "unbound-variable")
    it "rejects an undeclared alternative" do
        check "(do (type Color 'red 'blue) (construct Color 'green))" (Left "type-error")
    it "rejects missing, extra and mistyped fields" do
        let point fields = check ("(do (type Point (:x Integer :y Integer)) (construct Point " <> fields <> "))")
                (Left "type-error")
        point "(:x 1)"
        point "(:x 1 :y 2 :z 3)"
        point "(:x \"one\" :y 2)"
    it "checks nested records during construction" do
        check "(do (type Point (:x Integer)) (type Segment (:start Point)) \
            \(construct Segment (:start (:x \"one\"))))" (Left "type-error")

check :: Text -> Either Text Expr -> Expectation
check source expected = case parseGlue source of
    Left err -> expectationFailure (show err)
    Right ast -> runEvalSimple (eval (compile ast)) (envFromModules [builtin, types]) >>= \case
        Left (EvalError _ (RuntimeException tag _)) -> Left tag `shouldBe` expected
        Right (actual, _) -> Right actual `shouldBe` expected
