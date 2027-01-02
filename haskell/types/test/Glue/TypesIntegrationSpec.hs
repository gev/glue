module Glue.TypesIntegrationSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Glue.Compile (compile)
import Glue.Eval (eval, runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.Bool (bool)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.List (list)
import Glue.Lib.Math.Arithmetic (arithmetic)
import Glue.Lib.Types (types)
import Glue.Lib.Types.Value (Expr)
import Glue.Module (envFromModules)
import Glue.Parse (parseGlue)
import Test.Hspec

evaluate :: Text -> Expr -> Expectation
evaluate source expected = case parseGlue source of
    Left err -> expectationFailure (show err)
    Right ast -> do
        let env = envFromModules [builtin, bool, arithmetic, list, types]
        runEvalSimple (eval (compile ast)) env >>= \case
            Left err -> expectationFailure (show err)
            Right (actual, _) -> actual `shouldBe` expected

spec :: Spec
spec = describe "Glue types integration" do
    it "filters using a predicate defined in Glue" do
        evaluate "(do (def (even? x) (== (% x 2) 0)) (type Even even?) (filter (valid? Even) (list 1 2 3 4)))"
            (List [Integer 2, Integer 4])
    it "applies a partial native function and a Glue closure to the same values" do
        let source = Text.unlines
                [ "(do"
                , "  (type Adult (intersection Integer (<= 18)))"
                , "  (def (adult? age) (>= age 18))"
                , "  (type AdultByClosure (intersection Integer adult?))"
                , "  (def ages (list 17 18 19))"
                , "  (list (filter (valid? Adult) ages)"
                , "        (filter (valid? AdultByClosure) ages)))"
                ]
            adults = List [Integer 18, Integer 19]
        evaluate source (List [adults, adults])
    it "keeps the bounds captured by a nested type family" do
        let source = Text.unlines
                [ "(do"
                , "  (def (between? low high x) (and (>= x low) (<= x high)))"
                , "  (type (Range low high) (intersection Integer (between? low high)))"
                , "  (type (ChannelIndex count) (Range 1 count))"
                , "  (type Index (ChannelIndex 2))"
                , "  (filter (valid? Index) (list 0 1 2 3 1.5 void)))"
                ]
        evaluate source (List [Integer 1, Integer 2])
    it "matches a computed type with a captured parameter" do
        evaluate "(do (def (divisible-by n x) (== (% x n) 0)) (type (Divisible n) (divisible-by n)) (match 9 ((Divisible 2) 2) ((Divisible 3) 3) (_ 0)))"
            (Integer 3)
    it "constructs and destructures a record with quoted alternatives" do
        evaluate "(do (type Color 'red 'blue) (type House (:color Color :id Integer)) (def h (construct House (:color 'red :id 42))) (match h ((House :color 'red :id ?id) ?id) (_ 0)))"
            (Integer 42)
    it "restores outer bindings after a match" do
        evaluate "(do (def ?id 7) (match (:id 42) ((Object :id ?id) ?id)) ?id)" (Integer 7)
    it "passes a type through a function and returns a new type" do
        evaluate "(do (def (except t) (difference Any t)) (type T (intersection (except Number) (union Symbol Never))) (valid? T 'red))"
            (Bool True)
    it "passes a quoted symbol to a Glue predicate" do
        evaluate "(do (def (red? x) (== x 'red)) (type Red red?) (valid? Red 'red))" (Bool True)
    it "distinguishes Void from Never" do
        evaluate "(list (valid? Void void) (valid? Never void) (valid? Void 0))"
            (List [Bool True, Bool False, Bool False])
    it "uses Number in type algebra" do
        evaluate "(filter (valid? (difference Number Integer)) (list 1 1.5 void))"
            (List [Float 1.5])
    it "recognizes both boolean literals and matches false as Bool" do
        evaluate "(list (valid? Bool true) (valid? Bool false) (match false (Bool 1) (_ 0)))"
            (List [Bool True, Bool True, Integer 1])
    it "checks lists of computed types" do
        evaluate "(do (type Colors (List (union Symbol String))) (list (valid? Colors (list 'red 'blue)) (valid? Colors (list 'red 1))))"
            (List [Bool True, Bool False])
    it "matches nested numeric lists" do
        evaluate "(do (type Matrix (List (List Number))) (match (list (list 1 2.5) ()) (Matrix true) (_ false)))"
            (Bool True)
    it "distinguishes empty and heterogeneous lists" do
        evaluate "(list (valid? (List Never) ()) (valid? (List Never) (list 1)) (valid? (List Any) (list 1 'red)))"
            (List [Bool True, Bool False, Bool True])
    it "validates a whole house before binding its name in match" do
        let source = Text.unlines
                [ "(do"
                , "  (type LampKind 'lamp)"
                , "  (type SensorKind 'sensor)"
                , "  (type Lamp (:kind LampKind :on Bool))"
                , "  (type Sensor (:kind SensorKind :samples (List Number)))"
                , "  (type Device (union Lamp Sensor))"
                , "  (type Room (:devices (List Device)))"
                , "  (type Floor (:rooms (List Room)))"
                , "  (type House (:name String :floors (List Floor)))"
                , "  (def (house samples)"
                , "    (:name \"Oak\" :floors (list"
                , "      (:rooms ())"
                , "      (:rooms (list"
                , "        (:devices ())"
                , "        (:devices (list (:kind 'lamp :on false)"
                , "                        (:kind 'sensor :samples samples))))))))"
                , "  (def good (house (list 20 21.5)))"
                , "  (def bad (house (list 20 \"21.5\")))"
                , "  (def (identify h) (match h ((House :name ?name) ?name) (_ void)))"
                , "  (list (valid? House good) (valid? House bad) (identify good) (identify bad)))"
                ]
        evaluate source (List [Bool True, Bool False, String "Oak", Void])
