module Main (main) where

import Control.Monad (forM_, unless)
import Data.Text (Text)
import Glue.Compile (compile)
import Glue.Eval (Eval, eval, runEvalSimple)
import Glue.IR (IR)
import Glue.Lib.Builtin (builtin)
import Glue.Module (envFromModules)
import Glue.Parse (parseGlue)
import Logic.Glue.Lib.Kanren (kanren)
import Logic.Glue.Lib.Relational (relational)
import Logic.Glue.Lib.TypedKanren (typedKanren)

main :: IO ()
main = forM_ [kanren, typedKanren] $ \backend -> do
    let environment = envFromModules [relational, backend, builtin]
        query source = do
            ast <- either (fail . show) pure (parseGlue source)
            runEvalSimple (eval (compile ast :: IR Eval)) environment
    forM_ examples $ \(source, expected) -> do
        result <- query source
        case result of
            Left err -> fail (show err)
            Right (value, _) -> unless (show value == expected) $
                fail (show source <> " expected " <> expected <> ", got " <> show value)
    forM_ invalid $ \source -> do
        result <- query source
        case result of
            Left _ -> pure ()
            Right _ -> fail ("Unexpected success: " <> show source)

examples :: [(Text, String)]
examples =
    [ ("(do (def (left_of ?a ?b) (any (all (equal ?a first) (equal ?b second)) (all (equal ?a second) (equal ?b third)))) (def (next_to ?a ?b) (any (left_of ?a ?b) (left_of ?b ?a))) (def clue (equal ?middle second)) (solve (?where) clue (next_to first ?middle) (next_to ?middle ?where) (different ?where first)))", "(:where third)")
    , ("(solve (?x) (any (equal ?x red) (equal ?x blue)) (different ?x red))", "(:x blue)")
    , ("(do (def (pick x y) (all (equal x y) (equal _ a) (equal _ b))) (solve ((?a ?b) (?b ?a)) (pick red ?a) (pick blue ?b)))",
       "(:rows ((red blue) (blue red)))")
    , ("(do (def (edge a b) (any (all (equal a first) (equal b second)) (all (equal a second) (equal b third)))) (solve (?x) (edge first ?via) (edge ?via ?x)))",
       "(:x third)")
    , ("(do (def goal (equal ?x red)) (solve (?x) goal (equal ?x blue)))", "()")
    , ("(do (def goal (equal ?x red)) (solve goal (# ?x)))", "(:x red)")
    , ("(do (def (local x) (all (equal ?tmp x) (different ?tmp green))) (solve (?x) (local red) (local blue) (equal ?x ok)))",
       "(:x ok)")
    , ("(do (def (choose ?x) (any (equal ?x red) (equal ?x blue))) (solve (?x) (choose ?x) (different ?x blue)))", "(:x red)")
    , ("(do (def clue (all (equal ?pos first) (different ?pos second))) (def (at x) (equal x ?pos)) (solve (?x) clue (at ?x)))", "(:x first)")
    , ("(do (def (id x) x) (solve (?x) (equal ?x (id red))))", "(:x red)")
    , ("(solve (?x) (equal ?x red) (different ?x red))", "()")
    , ("(solve (?x) (equal ?x red))", "(:x red)")
    , ("(do (def red (atom 'blue)) (solve (?x) (equal ?x red)))", "(:x blue)")
    , ("(do (def g (different ?a red)) (solve (?a) g (equal ?a red)))", "()")
    , ("(solve (all (equal ?x red) (different ?x blue)) (# ?x))", "(:x red)")
    , ("(do (def x (var 'x)) (solve (equal x (atom 'red)) (# x)))", "(:x red)")
    , ("(solve (?x) (any (equal ?x red) (equal ?x blue)))", "((:x red) (:x blue))")
    , ("(solve ((?x)) (any (equal ?x red) (equal ?x blue)))", "((:rows ((red))) (:rows ((blue))))")
    , ("(solve (?houses) (equal ?houses ((?c ?n))) (equal ?c yellow) (equal ?n norwegian))",
       "(:houses ((yellow norwegian)))")
    , ("(solve (?houses) (equal ?houses ((?c))) (equal ?c yellow) (equal ?c blue))", "()")
    , ("(solve (?houses) (equal ?houses ((?c))) (any (equal ?c red) (equal ?c blue)))",
       "((:houses ((red))) (:houses ((blue))))")
    , ("(do (def answer (solve (?houses) (equal ?houses ((?x))) (equal ?x red))) answer.houses)", "((red))")
    , ("(solve (?x) (equal ?street ((?x ?x))) (equal ?street (# (# blue blue))))", "(:x blue)")
    , ("(solve (?x) (equal ?street ((?x ?x))) (equal ?street (# (# red blue))))", "()")
    , ("(solve (?x) (equal ?x red) (different (?x blue) (# red blue)))", "()")
    , ("(solve (?x) (equal ?x ()))", "(:x ())")
    ]

invalid :: [Text]
invalid =
    [ "(solve (?x) (unknown ?x))"
    , "(solve (?x) (equal ?x red blue))"
    ]
