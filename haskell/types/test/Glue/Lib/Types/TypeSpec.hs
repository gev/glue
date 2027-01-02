module Glue.Lib.Types.TypeSpec (spec) where

import Data.Map.Strict qualified as Map
import Glue.Env (lookupLocal)
import Glue.Eval (getEnv)
import Glue.IR (IR (..))
import Glue.Lib.Types.Helpers
import Glue.Lib.Types.Type
import Glue.Lib.Types.Value
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.Types.Type" do
    it "binds a named enumeration" do
        let run = do
                _ <- declareImpl [Symbol "Digit", Integer 1, Integer 2]
                env <- getEnv
                case lookupLocal "Digit" env of
                    Just t -> schemaOf t >>= flip accepts (Integer 2)
                    Nothing -> failure "Missing type"
        run `returns` True
    it "rejects empty or duplicate alternatives" do
        fails (declareImpl [Symbol "Empty"])
        fails (build [Integer 1, Integer 1])
    it "rejects duplicate parameters" do
        fails (declareImpl [List [Symbol "T", Symbol "x", Symbol "x"], one])
    it "builds a record with a nested schema" do
        let field = Object . Map.singleton "x"
            run = do
                schema <- build [field one] >>= schemaOf
                accepts schema (field (Integer 1))
        run `returns` True
