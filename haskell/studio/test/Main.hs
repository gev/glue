-- | Integration tests at the Glue and Haskell boundary. Keep the report oracle independent of
-- the production formatter and the failure-list checks in Glue.
module Main (main) where

import Control.Monad (unless)
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval)
import Glue.IR (IR (Integer, List, String, Symbol), objectLookup)
import Lighting (runLighting, runConnections, runQuery)
import Report (renderReport, renderQuery)
import System.Exit (exitFailure)

-- | Require at least one renderer fixture, exercise every row and then evaluate the domain tests
-- in a separate Glue runtime. Only an empty list of failed assertions represents success. A
-- changed fixture shape fails explicitly rather than silently skipping the checks.
main :: IO ()
main = do
    -- Load the synthetic renderer inputs first. Empty fixtures should be visible as a test
    -- setup error.
    cases <- runLighting "tests/lighting/report_cases.glue"
    case cases of
        List rows@(_ : _) -> mapM_ checkReport rows
        _ -> fail "Expected nonempty report cases"
    -- Filtering the table by run must preserve the original core order and
    -- endpoints. Check the command entry and the renderer together.
    List links <- runConnections
    List cores <- runQuery "wire" "C1"
    unless (cores == take 3 links && length cores == 3) (fail "Unexpected cable rows")
    List paths <- runQuery "trace" "W1"
    unless ("L1" `T.isInfixOf` renderQuery "trace" paths) (fail "Missing load on jumper trace")
    List matches <- runQuery "load" "L1"
    unless (renderQuery "load" matches == "Группа L1 · реле A1.1 · автомат QF1\n")
        (fail "Unexpected branch summary")
    -- Each example must display the result of the corresponding live lookup.
    entry <- runLighting "main.glue"
    Just (List questions) <- pure (objectLookup "questions" entry)
    Just (ok, output) <- pure (renderReport entry)
    unless (ok && length questions == 6 && renderQuery "wire" links `T.isInfixOf` output)
        (fail "Incomplete default report")
    let examples = drop 1 (T.splitOn "\n\n" (snd (T.breakOn "Вопросы и ответы" output)))
    unless (length examples == length questions) (fail "Expected one answer per question")
    mapM_ checkAnswer (zip examples questions)
    -- The regression module imports the project explicitly. Its exported list contains only
    -- failed comparisons.
    result <- runLighting "tests/lighting/tests.glue"
    case result of
        List [] -> putStrLn "OK"
        List failures -> mapM_ print failures >> exitFailure
        _ -> fail ("Expected a list of test failures, got " ++ show result)

-- | A change to a project tag must affect the question and its computed answer together.
checkAnswer :: (Text, IR Eval) -> IO ()
checkAnswer (example, item) = do
    Just (Symbol command) <- pure (objectLookup "command" item)
    Just (String tag) <- pure (objectLookup "tag" item)
    List expected <- runQuery command tag
    Just (List actual) <- pure (objectLookup "answers" item)
    case T.lines example of
        prompt : answer : _ | tag `T.isInfixOf` prompt, "?" `T.isSuffixOf` prompt,
            actual == expected, not (T.null (T.strip answer)) -> pure ()
        _ -> fail ("Incorrect question or answer for " ++ T.unpack tag)

-- | Build the expected complete output from the original synthetic branch and marking policy. The
-- valid case must show the correct conductor associations, sleeve strings and ordered terminal
-- pairs. The broken case must report the missing wire, retain the catalog gap and suppress
-- printable marks. Neither expected value is extracted from the rendered output.
checkReport :: IR m -> IO ()
checkReport sample = do
    -- Select a top-level report in the fixture. The original path and the two results are
    -- siblings.
    let at = flip objectLookup
        -- Follow a nested record path. A missing intermediate field short-circuits the
        -- remaining lookups.
        value keys = foldl (>>=) (Just sample) (map objectLookup keys)
        -- Read device identifiers, enum names and integers from the original input path. An
        -- invalid fixture should fail rather than supply a placeholder.
        text keys = case value ("path" : keys) of
            Just (String s) -> s
            Just (Integer n) -> T.pack (show n)
            Just (Symbol s) -> s
            _ -> error ("Missing fixture field: " ++ show keys)
        -- The lighting group supplies the device name common to the three cable rows.
        load = text ["load", "id"]
        -- Use the installed module tag, independent of the relay family name.
        unit = text ["channel", "module", "id"]
        -- The selected channel appears in the endpoint sleeve and in two contact descriptions.
        channel = text ["channel", "index"]
        -- Use one device ID for the protection terminal and the missing catalog field.
        breaker = text ["breaker", "id"]
        -- Identify the multicore run independently of its printed sleeve.
        cable = text ["cable", "id"]
        -- The wire ID is also the subject of the missing-jumper violation.
        wire = text ["jumper", "id"]
        -- The project supply determines the number displayed on the load port.
        voltage = text ["load", "supply", "voltage_v"]
        -- Read the fixture model’s outgoing terminal and remove its symbolic prefix. This input
        -- is varied separately from the relay channel.
        terminal = T.drop (T.length "terminal_") (text ["breaker", "model", "outgoing", "terminal"])
        -- Compose the endpoint address directly from the selected device and channel.
        port = unit <> "." <> channel
        -- Compute the expected pair from the input policy without invoking the production label
        -- generator. A single branch reserves the initial ordinal and its successor.
        marks = case (value ["policy", "mode"], value ["policy", "first"]) of
            (Just (Symbol "endpoints"), _) -> (load <> "-" <> port, port <> "-" <> breaker)
            (Just (Symbol "sequential"), Just (Integer n)) -> (T.pack (show n), T.pack (show (n + 1)))
            _ -> error "Invalid marking policy in report case"
        -- The prefix is common to three cores. Each role below chooses its own destination.
        supply = "  " <> load <> ", группа света, порт " <> voltage <> " В, контакт "
        -- Both contact descriptions use the same channel, with opposite contact names.
        relay = unit <> ", канал реле " <> channel
        -- Both synthetic breaker models lack capacity data. Even a failed topology must retain
        -- this separate catalog section.
        missing =
            [ "Недостающие параметры: 1"
            , breaker <> " — уточните отключающую способность автомата (кА) по карточке выбранной модели."
            ]
        -- Check all three cable cores in the submitted order, followed by the reversed jumper.
        -- A correct label printed on the wrong run must fail this comparison.
        -- Render the expected lines independently, including a terminating newline.
        expected = ["Нарушения: 0"] ++ missing ++
            [ ""
            , "Маркировка и соединения"
            , "Кабель " <> cable <> " — на обоих концах «" <> fst marks <> "»"
            , supply <> "PE ↔ " <> text ["earth", "id"] <> ", шина"
            , supply <> "L ↔ " <> relay <> ", вход"
            , supply <> "N ↔ " <> text ["neutral", "id"] <> ", шина"
            , "Провод " <> wire <> " — на обоих концах «" <> snd marks <> "»"
            , "  " <> breaker <> ", выход автомата, клемма " <> terminal <> " ↔ " <> relay <> ", выход"
            ]
        -- Removing the jumper changes the status and removes the entire labels section. The
        -- missing model data stays visible.
        broken = ["Нарушения: 1", wire <> " — отсутствует соединение jumper"] ++ missing
    checkOutput (at sample "valid") True expected
    checkOutput (at sample "invalid") False broken

-- | Render one report and compare its success flag and full text, including section counts, line
-- order and final newline. The outer Maybe distinguishes a malformed report from a well-formed
-- failing report. Include both sides when the equality check fails.
checkOutput :: Maybe (IR m) -> Bool -> [Text] -> IO ()
checkOutput report valid linesExpected = do
    -- A missing report and an unrecognized object both fail the comparison with a present
    -- expected result.
    let actual = report >>= renderReport
        -- Check all three cable cores in the submitted order, followed by the reversed jumper.
        -- A correct label printed on the wrong run must fail this comparison.
        -- Render the expected lines independently, including a terminating newline.
        expected = Just (valid, T.unlines linesExpected)
    unless (actual == expected) $
        fail ("Expected " ++ show expected ++ ", got " ++ show actual)
