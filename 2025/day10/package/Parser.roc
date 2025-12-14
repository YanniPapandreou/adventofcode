module [parse_input]

import Types exposing [Diagram, Button, JoltageReqs, Machine, Machines]

parse_input : Str -> Machines
parse_input = |input|
    input
    |> Str.trim
    |> Str.split_on("\n")
    |> List.map(parse_line)

parse_line : Str -> Machine
parse_line = |line|
    parts = line |> Str.trim |> Str.split_on(" ")
    parts
    |> List.walk(
        { diagram: { on: [], length: 0 }, schematics: [], joltage_reqs: [] },
        |machine, part|
            if Str.starts_with(part, "[") and Str.ends_with(part, "]") then
                { machine & diagram: parse_diagram(part) }
            else if Str.starts_with(part, "[") then
                crash "parse_line: Missing closing ']' in diagram part"
            else if Str.ends_with(part, "]") then
                crash "parse_line: Missing opening '[' in diagram part"
            else if Str.starts_with(part, "(") and Str.ends_with(part, ")") then
                { machine & schematics: List.append(machine.schematics, parse_schematic(part)) }
            else if Str.starts_with(part, "(") then
                crash "parse_line: Missing closing ')' in schematic part"
            else if Str.ends_with(part, ")") then
                crash "parse_line: Missing opening '(' in schematic part"
            else if Str.starts_with(part, "{") and Str.ends_with(part, "}") then
                { machine & joltage_reqs: parse_joltage_reqs(part) }
            else if Str.starts_with(part, "{") then
                crash "parse_line: Missing closing '}' in joltage_reqs part"
            else if Str.ends_with(part, "}") then
                crash "parse_line: Missing opening '{' in joltage_reqs part"
            else
                machine,
    )

parse_diagram : Str -> Diagram
parse_diagram = |s|
    s
    |> Str.replace_each("[", "")
    |> Str.replace_each("]", "")
    |> Str.to_utf8
    |> List.walk_with_index(
        { on: [], length: 0 },
        |state, char, i|
            when char is
                '.' -> { state & length: state.length + 1 }
                '#' -> { on: List.append(state.on, i), length: state.length + 1 }
                _ -> crash "parse_diagram: unexpected character",
    )

parse_schematic : Str -> Button
parse_schematic = |s|
    schematic =
        s
        |> Str.replace_each("(", "")
        |> Str.replace_each(")", "")
        |> Str.split_on(",")
        |> List.map_try(
            |num_str| Str.to_u64(num_str),
        )
    when schematic is
        Ok schm -> schm
        Err _ -> crash "parse_schematic: invalid number"

parse_joltage_reqs : Str -> JoltageReqs
parse_joltage_reqs = |s|
    reqs =
        s
        |> Str.replace_each("{", "")
        |> Str.replace_each("}", "")
        |> Str.split_on(",")
        |> List.map_try(
            |num_str| Str.to_u64(num_str),
        )
    when reqs is
        Ok rqs -> rqs
        Err _ -> crash "parse_joltage_reqs: invalid number"
