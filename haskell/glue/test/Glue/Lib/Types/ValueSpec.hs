module Glue.Lib.Types.ValueSpec (spec) where

import Data.Map.Strict qualified as Map
import Glue.IR (IR (..))
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Value" do
    it "checks the exact set of record fields" do
        let schema = Record (Map.singleton "x" (Choices [Integer 1]))
            record = Object . Map.fromList
            x = ("x", Integer 1)
        traverse (accepts schema) [record [x], record [], record [x, ("y", Void)], record [("x", Void)], Void]
            `returns` [True, False, False, False, False]
    it "passes symbols and lists to predicates as data" do
        let check x = testPredicate (NativeFunc (pure . Bool . (== x))) x
        traverse check [Symbol "missing", List [Symbol "missing", Void]] `returns` [True, True]
    it "rejects a non-boolean predicate result" do
        fails (Bool <$> testPredicate (NativeFunc pure) (Integer 1))
    describe "house with floors, rooms and devices" do
        let record = Record . Map.fromList
            lamp = record [("kind", Choices [Symbol "lamp"]), ("on", Choices [Bool True, Bool False])]
            sensor = record [("kind", Choices [Symbol "sensor"]), ("samples", ListOf number)]
            number = Predicate $ \case
                Integer{} -> pure True
                Float{} -> pure True
                _ -> pure False
            room = record [("devices", ListOf (Union lamp sensor))]
            level = record [("rooms", ListOf room)]
            house = record [("floors", ListOf level)]
            field key = Object . Map.singleton key
            light = Object (Map.fromList [("kind", Symbol "lamp"), ("on", Bool False)])
            probe samples = Object (Map.fromList [("kind", Symbol "sensor"), ("samples", samples)])
            check device = accepts house $ field "floors" $ List
                [ field "rooms" (List [])
                , field "rooms" (List [field "devices" (List []), field "devices" (List [light, device])])
                ]
        it "accepts mixed devices, numeric samples and empty rooms" do
            check (probe (List [Integer 20, Float 21.5])) `returns` True
        it "rejects a bad final sample on the second floor" do
            check (probe (List [Integer 20, String "21.5"])) `returns` False
        it "rejects a scalar instead of a sample list" do
            check (probe (Integer 20)) `returns` False
        it "rejects a sensor missing its samples" do
            check (field "kind" (Symbol "sensor")) `returns` False
        it "rejects a sensor carrying lamp fields" do
            check (Object (Map.fromList [("kind", Symbol "sensor"), ("on", Bool True)])) `returns` False
