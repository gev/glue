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
import Logic.Glue.Lib.Prolog (prolog)
import Logic.Glue.Lib.Relational (relational)
import Logic.Glue.Lib.TypedKanren (typedKanren)

main :: IO ()
main = do
    sharedTests
    kanrenTests

kanrenTests :: IO ()
kanrenTests = forM_ [kanren, typedKanren] $ \backend -> do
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

-- The same source should work with every backend.
sharedTests :: IO ()
sharedTests = forM_ [[prolog, builtin], [relational, kanren, builtin], [relational, typedKanren, builtin]] $ \modules -> do
    let environment = envFromModules modules
    forM_ sharedExamples $ \(source, expected) -> do
        ast <- either (fail . show) pure (parseGlue source)
        result <- runEvalSimple (eval (compile ast :: IR Eval)) environment
        case result of
            Left err -> fail (show err)
            Right (value, _) -> unless (show value == expected) $
                fail (show source <> " expected " <> expected <> ", got " <> show value)

sharedExamples :: [(Text, String)]
sharedExamples =
    [ ("(do (def red 'ruby) (rule pick ((red))) (solve (?x) (pick ?x)))", "(:x ruby)")
    , ("(do (def red 'red) (solve (?x) (equal ?x red)))", "(:x red)")
    , ("(do (rule pick ((?x ?x)) ((?x ?y) (equal ?x red) (equal ?y blue))) (solve (?x) (pick red ?x) (equal ?x blue)))", "(:x blue)")
    , ("(do (rule outer ((?x) (inner ?x))) (rule inner ((red))) (solve (?x) (outer ?x)))", "(:x red)")
    , ("(do (rule edge ((?a ?b (?a ?b | _))) ((?a ?b (_ | ?tail)) (edge ?a ?b ?tail))) (rule test ((?x) (edge blue ?x (red blue green)))) (solve (?x) (test ?x)))", "(:x green)")
    , ("(do (rule colors ((?xs) (permute (red blue) ?xs))) (solve (?x) (equal ?xs (?x red)) (colors ?xs)))", "(:x blue)")
    , ("(do (rule test ((?x) (member ?x (red)) (equal ?x red))) (solve (?x) (test ?x)))", "(:x red)")
    ]

examples :: [(Text, String)]
examples =
    [ ("(do (def street '(first second third)) (rule left_of ((?left ?right (?left ?right | _))) ((?left ?right (_ | ?tail)) (left_of ?left ?right ?tail))) (rule next_to ((?a ?b ?xs) (left_of ?a ?b ?xs)) ((?a ?b ?xs) (left_of ?b ?a ?xs))) (solve (?where) (next_to second ?where street) (different ?where first)))", "(:where third)")
    , ("(do (rule pick ((?x ?x)) ((?x ?y) (equal ?x b) (equal ?y c))) (solve (?x) (pick b ?x) (different ?x b)))", "(:x c)")
    , ("(do (rule pair ((?item ?item))) (solve (?a ?b) (pair red ?a) (pair blue ?b)))", "(:a red :b blue)")
    , ("(do (def clue (equal ?x blue)) (rule paint ((?x) (equal ?x red))) (solve (?y) clue (paint ?y)))", "(:y red)")
    , ("(do (rule link ((red blue)) ((blue green))) (rule two ((?x ?y) (link ?x ?mid) (link ?mid ?y))) (solve (?x) (two red ?x)))", "(:x green)")
    , ("(do (rule first_pair ((?a ?b (?a ?b | _)))) (solve (?x) (first_pair a ?x '(a b c))))", "(:x b)")
    , ("(do (rule edge ((?a ?b (?a ?b | _))) ((?a ?b (_ | ?tail)) (edge ?a ?b ?tail))) (solve (?x) (edge f ?x '(a b c d e f g)) (edge ?x h '(g h))))", "(:x g)")
    , ("(do (rule edge ((?a ?b (?a ?b | _))) ((?a ?b (_ | ?tail)) (edge ?a ?b ?tail))) (solve (?x) (edge a ?x '(a))))", "()")
    , ("(do (rule ends ((?x) (all_different ?x blue) (member ?x (blue green)))) (solve (?x) (ends ?x)))", "(:x green)")
    , ("(do (rule eq2 ((?a ?b) (equal ?a ?b))) (def (pick x y) (eq2 x y)) (solve (?x) (pick ?x red)))", "(:x red)")
    , ("(do (rule q ((?x) (p ?x))) (rule p ((red))) (solve (?x) (q ?x)))", "(:x red)")
    , ("(do (rule free ((_ _ ?x))) (solve (?x) (free a b ?x) (equal ?x done)))", "(:x done)")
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
    , ("(solve (?head ?tail) (equal (?head | ?tail) '(red blue green)))",
       "(:head red :tail (blue green))")
    , ("(solve (?xs) (equal (?x ?x | ?tail) ?xs) (equal ?x red) (equal ?tail '(blue)))",
       "(:xs (red red blue))")
    , ("(solve (?x) (equal (?x | ?tail) ()))", "()")
    , ("(solve (?x) (equal (?x | ?tail) '(red)) (different (?x | ?tail) '(red)))", "()")
    , ("(solve (?x) (equal (?x | ?tail) '(red)) (equal ?tail ()))", "(:x red)")
    , ("(solve (?x) (all_different) (equal ?x ok))", "(:x ok)")
    , ("(solve (?x) (all_different ?x) (equal ?x red))", "(:x red)")
    , ("(solve (?x) (all_different ?x ?x) (equal ?x red))", "()")
    , ("(solve (?x) (all_different ?x ?y) (equal ?x red) (equal ?y blue))", "(:x red)")
    , ("(solve (?x) (all_different ?x ?y ?z) (equal ?y red) (equal ?z green) (equal ?x green))", "()")
    , ("(solve (?x) (all_different ?x blue red) (member ?x '(blue green red)))", "(:x green)")
    , ("(solve (?x) (all_different a b c d e f g) (equal ?x ok))", "(:x ok)")
    , ("(solve (?x) (all_different a b c d e f a) (equal ?x ok))", "()")
    , ("(solve (?x) (all_different (# ?x blue) (# red blue)) (equal ?x red))", "()")
    , ("(solve (?x) (any (all_different) (equal ?x blue)) (equal ?x red))", "(:x red)")
    , ("(do (def (distinct a b c) (all_different a b c)) (solve (?x) (distinct red ?x blue) (equal ?x blue)))", "()")
    , ("(solve (?xs) (permute (red blue) ?xs))", "((:xs (red blue)) (:xs (blue red)))")
    , ("(solve (?xs) (permute ?xs (red blue)))", "((:xs (red blue)) (:xs (blue red)))")
    , ("(solve (?x) (permute (a b c) (b ?x a)))", "(:x c)")
    , ("(solve (?x) (permute (?x a) (a b)))", "(:x b)")
    , ("(solve (?xs) (permute () ?xs))", "(:xs ())")
    , ("(solve (?xs) (permute (a) ?xs))", "(:xs (a))")
    , ("(solve (?xs) (permute (a a) ?xs))", "((:xs (a a)) (:xs (a a)))")
    , ("(solve (?x) (permute (a b) (?x ?x)))", "()")
    , ("(solve (?x) (permute (a b) (?x)))", "()")
    , ("(solve (?x) (permute (a b c) (?x | ?rest)) (equal ?rest '(a c)))", "(:x b)")
    , ("(solve (?x) (equal ?xs '(red blue)) (permute ?xs ?x))", "((:x (red blue)) (:x (blue red)))")
    , ("(solve (?x) (equal ?xs '(blue red)) (permute ?x ?xs) (different ?x ?xs))", "(:x (red blue))")
    , ("(do (rule shuffle ((?xs ?ys) (permute ?xs ?ys))) (solve (?x) (shuffle '(a b) ?x)))", "((:x (a b)) (:x (b a)))")
    , ("(solve (?x) (permute (a b c) (?x ?y ?z)) (equal ?z b) (different ?x a))", "(:x c)")
    , ("(solve (?x) (permute ?x ?y))", "()")
    , ("(do (def street '(a b c)) (solve (?x) (permute street (?x ?y ?z)) (equal ?z b) (different ?x a)))", "(:x c)")
    , ("(do (rule colors ((?x ?y) (permute (red blue) (?x ?y)))) (solve (?x) (colors blue ?x)))", "(:x red)")
    , ("(solve (?x) (member ?x '(yellow blue red)))", "((:x yellow) (:x blue) (:x red))")
    , ("(solve (?x) (member ?x ()))", "()")
    , ("(solve (?x) (member ?x '(red red)))", "((:x red) (:x red))")
    , ("(solve (?x) (equal ?xs '(a b c d e f g)) (member ?x ?xs) (equal ?x g))", "(:x g)")
    , ("(solve (?x) (equal ?tail '(c d)) (member ?x (a b | ?tail)) (equal ?x c))", "(:x c)")
    , ("(solve (?x) (member (?x | ?rest) '((a b) (c d))) (equal ?x c))", "(:x c)")
    , ("(solve (?x) (member ?x '(a b c)) (member ?x '(e d b)))", "(:x b)")
    , ("(do (def (edge a b xs) (any (equal (a b | ?rest) xs) (all (equal (?head | ?tail) xs) (delay (edge a b ?tail))))) (solve (?x) (edge f ?x '(a b c d e f g)) (edge ?x h '(g h))))", "(:x g)")
    ]

invalid :: [Text]
invalid =
    [ "(solve (?x) (unknown ?x))"
    , "(solve (?x) (equal (?x | ?a ?b) '(a b)))"
    , "(solve (?x) (equal (| ?x) '(a b)))"
    , "(solve (?x) (equal (?x | ?a | ?b) '(a b)))"
    , "(solve (?x) (member ?x red blue))"
    , "(solve (?x) (permute ?x))"
    , "(solve (?x) (permute ?x ?y ?z))"
    , "(solve (?x) (delay (unknown ?x)))"
    , "(do (def (pick x y) (equal x y)) (solve (?x) (delay (pick ?x))))"
    , "(solve (?x) (equal ?x red blue))"
    , "(rule broken)"
    , "(rule broken (red))"
    , "(rule broken ((?x)) ((?x ?y)))"
    , "(do (rule malformed ((?a | ?b ?c))) (solve (?x) (malformed ?x red blue green)))"
    , "(do (rule broken (((?a | ?b ?c)))) (solve (?x) (broken ?x)))"
    , "(do (rule missing ((?x) (unknown ?x))) (solve (?x) (missing ?x)))"
    ]
