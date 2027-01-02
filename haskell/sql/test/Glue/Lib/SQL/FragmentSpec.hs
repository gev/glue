module Glue.Lib.SQL.FragmentSpec (spec) where

import Data.Either (isLeft)
import Glue.Eval (runEvalSimple)
import Glue.IR (IR (..))
import Glue.Lib.SQL.Fragment
import Test.Hspec

spec :: Spec
spec = describe "Glue.Lib.SQL.Fragment" do
    it "quotes an identifier as a single name and doubles embedded quotes" do
        identifier "a.\"b" `shouldBe` Fragment "\"a.\"\"b\"" []

    it "keeps positional parameters in SQL order across nested fragments" do
        let values = [String "?", Integer 2, Bool False]
        parens (separate ", " (map parameter values)) `shouldBe` Fragment "(?, ?, ?)" values

    it "omits separators around an empty clause" do
        separate " AND " [] `shouldBe` mempty

    it "inlines CHECK parameters while preserving quoted question marks" do
        let sql = identifier "a\"?b" <> " = ? AND 'who''s ?' <> ?"
            values = [String "O'Reilly?'); --", Symbol "isn't"]
        check (sql{parameters = values})
            "\"a\"\"?b\" = 'O''Reilly?''); --' AND 'who''s ?' <> 'isn''t'"

    it "renders numeric, boolean and null literals in order" do
        let values = [Integer (-42), Float 1.25, Bool True, Bool False, Void]
        check (separate ", " (map parameter values)) "-42, 1.25, 1, 0, NULL"

    it "rejects missing and unused parameters and unterminated quotes" do
        invalid (Fragment "? + ?" [Integer 1])
        invalid (Fragment "'?'" [Integer 1])
        invalid (Fragment "\"unfinished" [])

    it "rejects NUL, nonfinite numbers and nonscalar values" do
        invalid (identifier "bad\0column")
        mapM_ (invalid . parameter)
            [String "a\0b", Symbol "a\0b", Float (1/0), Float (-1/0), Float (0/0), List []]
  where
    check fragment expected = do
        result <- runEvalSimple (inline fragment) [mempty]
        fmap fst result `shouldBe` Right expected
    invalid fragment = do
        result <- runEvalSimple (inline fragment) [mempty]
        result `shouldSatisfy` isLeft
