app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

n_batteries : U64
n_batteries = 12

main! = |_args|
    outputs = input |> parse_input |> solve_banks
    total_joltage =
        when outputs is
            Ok joltages -> List.sum(joltages)
            Err _ -> crash "Failed to solve all banks"
    Stdout.line!("The total output joltage is: ${Num.to_str(total_joltage)}")

parse_input : Str -> List (List U64)
parse_input = |in| in |> Str.trim |> Str.split_on("\n") |> List.map(parse_line)

parse_line : Str -> List U64
parse_line = |line|
    # dbg line
    res = line |> Str.trim |> Str.to_utf8 |> List.map(|char| Str.from_utf8_lossy([char])) |> List.map_try(Str.to_u64)
    when res is
        Ok(vals) -> vals
        Err _ -> crash "Invalid line: ${line}"

expect parse_line("12345") == [1, 2, 3, 4, 5]

solve_banks : List (List U64) -> Result (List U64) _
solve_banks = |banks| banks |> List.map_try(|bank| solve_bank(bank, n_batteries))

form_joltage : List U64, U64 -> Result U64 _
form_joltage = |labels, k|
    if List.len(labels) == k then
        labels |> List.reverse |> List.walk_with_index(0, |state, x, i| state + x * Num.pow_int(10, i)) |> Ok
    else
        Err "Can only select ${Num.to_str(n_batteries)} batteries"

solve_bank : List U64, U64 -> Result U64 _
solve_bank = |bank, k|
    n = List.len(bank)
    positions = if k < 2 then
        crash "k must be at least 2"
    else
        List.range({ start: At 0, end: Before k })
    positions
    |> List.walk(
        { acc: [], start: 0 },
        |state, pos|
            max_pick_index = n - (k - pos)
            choices_len = max_pick_index - state.start + 1
            choices = List.sublist(bank, { start: state.start, len: choices_len })
            # dbg {choices, start: state.start, choices_len}
            max_with_idx = max_with_index(choices)
            { acc: List.append(state.acc, max_with_idx.max), start: max_with_idx.index + state.start + 1 },
    )
    |> .acc
    |> form_joltage(k)

max_with_index : List U64 -> { max : U64, index : U64 }
max_with_index = |lst|
    lst
    |> List.walk_with_index(
        { max: 0, index: 0 },
        |state, x, i|
            if x > state.max then
                { max: x, index: i }
            else
                state,
    )

expect
    func_out = max_with_index([1, 1, 2, 3, 2, 1, 0])
    func_out == { max: 3, index: 3 }

expect
    func_out = max_with_index([1, 1, 3, 3, 2, 1, 0])
    func_out == { max: 3, index: 2 }

expect
    func_out = solve_bank([8, 1, 8, 1, 8, 1, 9, 1, 1, 1, 2, 1, 1, 1, 1], 4)
    func_out == Ok 9211

expect
    func_out = solve_bank([8, 1, 8, 1, 8, 1, 9, 1, 1, 1, 1, 2, 1, 1, 1], 12)
    func_out == Ok 888911112111
