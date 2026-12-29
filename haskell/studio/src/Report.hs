-- | Translate the structured validation result into the Russian CLI report. Device identities,
-- channel numbers, marks and terminal names come from the evaluated project.
module Report (renderReport, renderQuery) where

import Data.Text (Text)
import Data.Text qualified as T
import Glue.IR (IR (Integer, List, String, Symbol), objectLookup)

-- | Convert a single scalar field into display text. A string loses its surrounding quotes, a
-- symbol keeps its spelling and an integer prints in decimal. Unexpected values retain their
-- debug representation. A missing field is displayed as a question mark.
field :: Text -> IR m -> Text
field key row = case objectLookup key row of
    Just (String s) -> s
    Just (Symbol s) -> s
    Just (Integer n) -> T.pack (show n)
    Just value -> T.pack (show value)
    Nothing -> "?"

-- | The default entry includes examples. Standalone validation reports keep
-- their grouped wiring layout and the same exit-status rules.
renderReport :: IR m -> Maybe (Bool, Text)
renderReport entry = case objectLookup "validation" entry of
    Nothing -> renderValidation False entry
    Just report -> do
        List questions <- objectLookup "questions" entry
        (ok, output) <- renderValidation True report
        answers <- traverse renderAnswer questions
        pure (ok, "Проверка схемы\n" <> output <> "\nВопросы и ответы\n" <> T.concat answers)

-- | Present the same structured result that a single CLI lookup produces.
renderAnswer :: IR m -> Maybe Text
renderAnswer item = do
    Symbol command <- objectLookup "command" item
    String tag <- objectLookup "tag" item
    List rows <- objectLookup "answers" item
    question <- case command of
        "relay" -> Just ("Какие группы света подключены к модулю реле " <> tag <> "?")
        "breaker" -> Just ("Какие группы света защищает автомат " <> tag <> "?")
        "load" -> Just ("Какой автомат и канал реле назначены группе света " <> tag <> "?")
        "wire" -> Just ("Что подключено к " <> tag <> "?")
        "trace" -> Just ("Что соединено с " <> tag <> " при замкнутом контакте реле?")
        _ -> Nothing
    let answer = case (command, rows) of
            ("relay", _ : _) -> T.unlines (map relayLoad rows)
            ("breaker", _ : _) -> T.unlines (map (("Группа " <>) . loadId) rows)
            ("load", _ : _) -> T.unlines (map protection rows)
            _ -> renderQuery command rows
    pure ("\n" <> question <> "\n" <> T.unlines (map ("  " <>) (T.lines answer)))
  where
    loadId row = maybe "?" (field "id") (objectLookup "load" row)
    relayLoad row = "Группа " <> loadId row <> ", канал " <> maybe "?" (field "index") (objectLookup "channel" row)
    protection row = case (objectLookup "breaker" row, objectLookup "channel" row) of
        (Just breaker, Just channel) | Just unit <- objectLookup "module" channel ->
            "Автомат " <> field "id" breaker <> ", реле " <> field "id" unit <> ", канал " <> field "index" channel
        _ -> "?"

-- | Only released labels can be printed. The full view also shows submitted
-- cores in project order, including any rows that failed validation.
renderValidation :: Bool -> IR m -> Maybe (Bool, Text)
renderValidation full report = do
    List issues <- objectLookup "violations" report
    List missing <- objectLookup "missing" report
    -- Connections and labels are optional for a diagnostics-only report. A missing list
    -- contributes no wiring rows.
    let links = rows "connections"
        -- The mark list fixes the order of the physical runs. A cable appears once even when
        -- several rows share its key.
        marks = rows "labels"
        -- Extract optional list fields while preserving their original order.
        rows key = case objectLookup key report of
            Just (List items) -> items
            _ -> []
        -- Count the same rendered rows that are printed. Empty lists still get a heading with
        -- zero.
        section title items = (title <> ": " <> T.pack (show (length items))) : items
        wiring
            | full = ["", "Таблица соединений", T.stripEnd (renderQuery "wire" links)]
                ++ if null marks then [] else "" : "Маркировка" : map (markHeader links) marks
            | null marks = []
            | otherwise = "" : "Маркировка и соединения" : map (renderMark links) marks
    pure (null issues, T.unlines $
        section "Нарушения" (map violation issues)
        ++ section "Недостающие параметры" (map missingField missing)
        ++ wiring)

-- | Render a catalog gap against the device that requires the value. The breaking-capacity
-- diagnostic includes the unit for the catalog lookup. Unknown field keys remain visible so new
-- findings stay identifiable.
missingField :: IR m -> Text
missingField item = field "subject" item <> " — " <> case field "field" item of
    "breaking_capacity_ka" -> "уточните отключающую способность автомата (кА) по карточке выбранной модели."
    key -> "не заполнено поле " <> key

-- | Translate the machine-readable rule into a short diagnostic. Include the subject on every
-- line. The detail disambiguates a conductor role or field when the rule is shared by several
-- checks. An unrecognized rule keeps both codes so the result remains actionable.
violation :: IR m -> Text
violation item = field "subject" item <> " — " <> message
  where
    -- The symbolic detail selects the affected conductor role, bus or marking field.
    detail = field "detail" item
    -- Keep the mapping keyed by rule symbols. The validator and the renderer can evolve
    -- independently.
    message = case field "rule" item of
        "wrong_endpoints" -> "проверьте оба конца соединения " <> detail
        "missing_connection" -> "отсутствует соединение " <> detail
        "duplicate_connection" -> "соединение указано несколько раз: " <> detail
        "unknown_channel" -> "номер канала выходит за пределы модуля"
        "channel_in_use" -> "канал уже занят другой группой света"
        "breaker_spec_mismatch" -> "для проекта требуется однополюсный автомат с характеристикой C"
        "rated_current_mismatch" -> "номинальный ток автомата расходится с требованием проекта"
        "supply_mismatch" -> "питание группы отличается от питания проекта"
        "relay_voltage_mismatch" -> "напряжение нагрузки вне диапазона контакта реле"
        "relay_current_kind_mismatch" -> "реле не поддерживает род тока нагрузки"
        "unsupported_wire" -> "марка провода не подходит для перемычки по правилам проекта"
        "invalid_power" -> "мощность группы должна быть положительной"
        "wrong_core_count" -> "для этой схемы требуется три жилы"
        "unsupported_cable" -> "сочетание кабеля и способа прокладки отсутствует в каталоге проекта"
        "wrong_bus" -> "ожидалась шина " <> detail
        "unknown_or_shared_conductor" -> "проверьте обозначение проводника, номер жилы и принадлежность линии"
        "invalid_id" -> "неверное обозначение устройства (" <> detail <> ")"
        "duplicate_id" -> "обозначение группы света повторяется"
        "conflicting_id" -> "одному обозначению соответствуют разные описания устройства"
        "empty_project" -> "в проекте нет линий"
        "label_mismatch" -> "маркировка на концах различается"
        "duplicate_label" -> "маркировка повторяется"
        "invalid_number" -> "начальный номер должен быть положительным"
        rule -> rule <> " (" <> detail <> ")"

-- | Render one physical run and all its conductor rows. Join on the internal run ID so endpoint
-- labels and numeric labels both identify the same connections. Preserve the supplied row order
-- and endpoint orientation. A multi-row run is rendered as a cable in this example and a single
-- row as a wire.
renderMark :: [IR m] -> IR m -> Text
renderMark links mark = T.intercalate "\n" (markHeader links mark : map connection runs)
  where
    runs = filter ((== field "conductor" mark) . field "conductor") links
    connection row = "  " <> terminal "a" row <> " ↔ " <> terminal "b" row

-- | Print a single sleeve instruction even for a multicore run.
markHeader :: [IR m] -> IR m -> Text
markHeader links mark = name <> key <> " — " <> label
  where
    key = field "conductor" mark
    runs = filter ((== key) . field "conductor") links
    -- The sample distinguishes its cable and jumper by the number of submitted rows for the
    -- run.
    name = if length runs > 1 then "Кабель " else "Провод "
    -- The two fields can disagree in supplied data. Read both before choosing a display form.
    start = field "start" mark
    -- Keep the second end available for explicit mismatch output.
    end = field "end" mark
    -- Collapse identical texts into one printable instruction. Preserve different texts
    -- verbatim when both are supplied.
    label = if start == end then "на обоих концах «" <> start <> "»"
            else "в начале «" <> start <> "», в конце «" <> end <> "»"

-- | Render one end of the connection selected by key. The nested port supplies the device, kind
-- and index. The terminal has a separate local name. Interpret the index as volts on a supply
-- and as the channel number on a relay. A numbered breaker terminal is read from the supplied
-- model label.
terminal :: Text -> IR m -> Text
terminal key row = case objectLookup key row of
    Just pin | Just port <- objectLookup "port" pin ->
        -- Read the port owner and terminal separately. The same contact name can appear on many
        -- devices.
        let device = field "device" port
            -- Read the local contact name from the terminal itself. Its port supplies the
            -- separate device and index.
            name = field "name" pin
            -- Keep the port index distinct from the number printed on a breaker terminal.
            index = field "index" port
        in device <> ", " <> case field "kind" port of
            "supply" -> "группа света, порт " <> index <> " В, контакт " <> name
            "contact" -> "канал реле " <> index <> ", " <> case name of
                "input" -> "вход"
                "output" -> "выход"
                _ -> name
            "distribution" -> "шина"
            "outgoing" | Just number <- T.stripPrefix "terminal_" name ->
                "выход автомата, клемма " <> number
            kind -> kind <> " " <> index <> ", " <> name
    _ -> "?"

-- | A successful lookup may return no rows. A trace includes the original core
-- and one shortest path per reachable terminal beyond its ends.
renderQuery :: Text -> [IR m] -> Text
renderQuery _ [] = "Совпадений нет.\n"
renderQuery command rows = T.unlines (heading ++ map render rows)
  where
    heading = ["Возможные пути при замкнутых контактах реле" | command == "trace"]
    render row = case command of
        "wire" -> connection row
        "trace" | Just link <- objectLookup "link" row, Just (List routes) <- objectLookup "routes" row ->
            T.intercalate "\n" (connection link : map route routes)
        _ | Just load <- objectLookup "load" row, Just channel <- objectLookup "channel" row,
            Just unit <- objectLookup "module" channel, Just breaker <- objectLookup "breaker" row ->
                "Группа " <> field "id" load <> " · реле " <> field "id" unit <> "."
                    <> field "index" channel <> " · автомат " <> field "id" breaker
        _ -> "?"
    -- Keep core indices visible even for a run with just one recorded row.
    key item = field "conductor" item <> "/" <> field "index" item
    connection item = key item <> "  " <> terminal "a" item <> " ↔ " <> terminal "b" item
    route item = case objectLookup "path" item of
        Just (List steps) -> "  " <> T.intercalate " → " (map step steps)
        _ -> "?"
    -- Contact edges are possible passages through one relay channel.
    step item | Just edge <- objectLookup "edge" item =
        let via = case objectLookup "relay" edge of
                Just _ -> "через контакт " <> field "relay" edge <> "." <> field "index" edge
                Nothing -> key edge
        in via <> " → " <> terminal "target" item
    step _ = "?"
