app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "example" as input : Str

Range : [Pair U64 U64]
Ranges : List Range
Operation : [Add, Multiply]
Problem : { nums : List U64, op : Operation }
Problems : List Problem

main! = |_args|
    problem_lines = split_into_problem_lines(input)
    problems = problem_lines |> List.map(parse_problem_row)
    total = solve(problems)
    Stdout.line!("The total is: ${Num.to_str(total)}")

split_lines : Str -> List Str
split_lines = |s| s |> Str.trim_start |> Str.split_on("\n") |> List.keep_if(|line| line != "")

find_ops_inds : Str -> List U64
find_ops_inds = |s|
    lines = split_lines(s)
    when List.last(lines) is
        Ok line ->
            line
            |> Str.to_utf8
            |> List.walk_with_index(
                [],
                |inds, char, i|
                    when char is
                        ' ' -> inds
                        _ -> List.append(inds, i),
            )

        Err _ -> crash "No lines found"

expect
    func_out = find_ops_inds(input)
    func_out == [0, 4, 8, 12]

inds_to_ranges : List U64, U64 -> Ranges
inds_to_ranges = |inds, end|
    indices = inds |> List.append(end)
    List.map2(indices, List.drop_first(indices, 1), Pair)

expect
    func_out = inds_to_ranges([0, 4, 8, 12], 14)
    func_out == [Pair 0 4, Pair 4 8, Pair 8 12, Pair 12 14]

extract_range : List a, Range -> List a
extract_range = |list, range|
    when range is
        Pair i j -> List.sublist(list, { start: i, len: j - i - 1 })

extract_ranges : List a, Ranges -> List (List a)
extract_ranges = |list, ranges| ranges |> List.map(|range| extract_range(list, range))

expect
    func_out = extract_ranges([0, 1, 2, 3, 4, 5, 6, 7], [Pair 2 5, Pair 5 8])
    func_out == [[2, 3], [5, 6]]

prepend_row : List a, List (List a) -> List (List a)
prepend_row = |row, cols|
    List.map2(row, cols, |v, col| List.prepend(col, v))

transpose : List (List a) -> List (List a)
transpose = |rows|
    out =
        when rows is
            [] -> []
            [[]] -> [[]]
            [row, ..] ->
                n_cols = List.len(row)
                rows |> List.walk(List.repeat([], n_cols), |cols, r| prepend_row(r, cols))
    out |> List.map(List.reverse)

split_into_problem_lines : Str -> List (List Str)
split_into_problem_lines = |in|
    lines = split_lines(in)
    end =
        when List.first(lines) is
            Ok l -> Str.count_utf8_bytes(l)
            Err _ -> crash "No lines found"
    inds = find_ops_inds(in)
    ranges = inds_to_ranges(inds, end + 1)
    lines |> List.map(|line| line |> Str.to_utf8 |> extract_ranges(ranges) |> List.map(Str.from_utf8_lossy)) |> transpose

expect
    func_out = split_into_problem_lines(input)
    func_out == [["123", " 45", "  6", "*  "], ["328", "64 ", "98 ", "+  "], [" 51", "387", "215", "*  "], ["64 ", "23 ", "314", "+  "]]

parse_problem_row : List Str -> Problem
parse_problem_row = |row|
    when row is
        [] -> crash "Empty problem row"
        [.. as num_strs, op_str] -> { nums: parse_num_strs(num_strs), op: parse_op_str(op_str) }

expect
    func_out = parse_problem_row(["64 ", "23 ", "314", "+  "])
    func_out == { nums: [623, 431, 4], op: Add }

parse_op_str : Str -> Operation
parse_op_str = |s|
    when Str.trim(s) is
        "+" -> Add
        "*" -> Multiply
        _ -> crash "Unknown operation: ${Str.trim(s)}"

transpose_num_strs : List Str -> List Str
transpose_num_strs = |num_strs|
    num_strs |> List.map(Str.to_utf8) |> transpose |> List.map(|chars| Str.from_utf8_lossy(chars))

expect
    func_out = transpose_num_strs(["64 ", "23 ", "314"])
    func_out == ["623", "431", "  4"]

parse_num_str : Str -> Result U64 _
parse_num_str = |s| s |> Str.trim |> Str.to_u64

parse_num_strs : List Str -> List U64
parse_num_strs = |num_strs|
    when List.map_try(transpose_num_strs(num_strs), parse_num_str) is
        Ok nums -> nums
        Err _ -> crash "Failed to parse number strings"

expect
    func_out = parse_num_strs(["64 ", "23 ", "314"])
    func_out == [623, 431, 4]

solve_problem : Problem -> U64
solve_problem = |prob|
    when prob.op is
        Add -> prob.nums |> List.walk(0, Num.add)
        Multiply -> prob.nums |> List.walk(1, Num.mul)

solve : Problems -> U64
solve = |probs| probs |> List.walk(0, |total, prob| total + solve_problem(prob))
