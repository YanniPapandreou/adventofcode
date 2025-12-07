app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "example" as input : Str

Operation : [Add, Multiply]
Problem : { nums : List U64, op : Operation }
Problems : List Problem

main! = |_args|
    problems = parse_input(input)
    dbg extract_problems(input)
    total = solve(problems)
    Stdout.line!("The total is ${Num.to_str(total)}")

split_lines : Str -> List Str
split_lines = |s| s |> Str.trim |> Str.split_on("\n")

parse_input : Str -> Problems
parse_input = |in|
    tmp =
        in
        |> split_lines
        |> List.map(
            |line|
                line
                |> Str.trim
                |> Str.split_on(" ")
                |> List.keep_if(|x| x != ""),
        )
    tmp |> transpose |> List.map(parse_problem_row)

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

expect
    func_out = transpose([[1, 2, 3], [4, 5, 6], [7, 8, 9]])
    func_out == [[1, 4, 7], [2, 5, 8], [3, 6, 9]]

parse_problem_row : List Str -> Problem
parse_problem_row = |row|
    when row is
        [] -> crash "Empty problem row"
        [.. as num_strs, op_str] -> { nums: parse_num_strs(num_strs), op: parse_op_str(op_str) }

parse_op_str : Str -> Operation
parse_op_str = |s|
    when s is
        "+" -> Add
        "*" -> Multiply
        _ -> crash "Unknown operation: ${s}"

parse_num_str : Str -> Result U64 _
parse_num_str = |s| Str.to_u64(s)

parse_num_strs : List Str -> List U64
parse_num_strs = |num_strs|
    when List.map_try(num_strs, parse_num_str) is
        Ok nums -> nums
        Err _ -> crash "Failed to parse number strings"

solve_problem : Problem -> U64
solve_problem = |prob|
    when prob.op is
        Add -> prob.nums |> List.walk(0, Num.add)
        Multiply -> prob.nums |> List.walk(1, Num.mul)

solve : Problems -> U64
solve = |probs| probs |> List.walk(0, |total, prob| total + solve_problem(prob))

find_separators : Str -> List U64
find_separators = |s|
    s
    # |> Str.trim
    |> Str.to_utf8
    |> List.walk_with_index({ inds: [], found_space: Bool.false }, |state, char, ind|
        when char is
            ' ' if Bool.not state.found_space -> { inds: List.append(state.inds, ind), found_space: Bool.true }
            ' ' -> { inds: state.inds, found_space: Bool.true }
            _ -> { inds: state.inds, found_space: Bool.false }
    ) |> .inds

expect
    func_out = find_separators("123 328  51 64 ")
    func_out == [3, 7, 11]

separators_to_ranges : List U64, U64 -> List [Pair U64 U64]
separators_to_ranges = |inds, end|
    indices = inds |> List.prepend(0) |> List.append(end)
    List.map2(indices, List.drop_first(indices, 1), Pair)

expect
    func_out = separators_to_ranges([3, 7, 11], 14)
    func_out == [Pair 0 3, Pair 3 7, Pair 7 11, Pair 11 14]

extract_range : List a, [Pair U64 U64] -> List a
extract_range = |list, range|
    when range is
        Pair i j -> List.sublist(list, { start: i, len: j - i })

expect
    func_out = extract_range([0,1,2,3,4,5,6,7], Pair 2 5)
    func_out == [2,3,4]

extract_ranges : List a, List [Pair U64 U64] -> List (List a)
extract_ranges = |list, ranges| ranges |> List.map(|range| extract_range(list, range))

expect
    func_out = extract_ranges([0,1,2,3,4,5,6,7], [Pair 2 5, Pair 5 8])
    func_out == [[2,3,4], [5,6,7]]


extract_problems : Str -> List (List Str)
extract_problems = |in|
    lines = in |> Str.split_on("\n")
    {seps, end} = when List.first(lines) is
        Ok header -> {seps: find_separators(header), end: List.len(Str.to_utf8(header))}
        Err _ -> crash "no lines"
    ranges = separators_to_ranges(seps, end)
    lines |> List.map(|line|
        line |> Str.trim_end |> Str.to_utf8 |> extract_ranges(ranges) |> List.map(Str.from_utf8_lossy)
    )
