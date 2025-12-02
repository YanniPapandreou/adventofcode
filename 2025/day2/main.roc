app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

Range : { start : U64, end : U64 }

main! = |_args|
    ranges = parse_input(input)
    answer = sum_all_invalid(ranges)
    Stdout.line!("The answer is: ${Num.to_str(answer)}")

parse_input = |in|
    in
    |> Str.split_on(",")
    |>
    List.map(parse_line)

parse_line : Str -> Range
parse_line = |line|
    parts = line |> Str.split_on("-") |> List.map_try(|v| Str.to_u64(Str.trim(v)))
    when parts is
        Ok(vals) ->
            s = List.get(vals, 0) |> Result.with_default(42)
            e = List.get(vals, 1) |> Result.with_default(42)
            { start: s, end: e }

        Err _ -> crash "Invalid input: ${line}"

# is_invalid : U64 -> Bool
# is_invalid = |n|
#     n_as_str = Num.to_str(n)
#     digits = Str.to_utf8(n_as_str)
#     n_digits = List.len(digits)
#     if n_digits % 2 != 0 then
#         Bool.false
#     else
#         # length is even; split and compare
#         halves = List.split_at(digits, n_digits // 2)
#         first = halves.before
#         second = halves.others
#         first == second

is_invalid : U64 -> Bool
is_invalid = |n|
    n_as_str = Num.to_str(n)
    digits = Str.to_utf8(n_as_str)
    n_digits = List.len(digits)
    max_chunk_size = n_digits // 2
    List.range({ start: At 1, end: At max_chunk_size })
    |> List.reverse
    |> List.walk_until(
        Bool.false,
        |_, chunk_size|
            if chunk_size == 0 then
                Continue Bool.false
            else if n_digits % chunk_size != 0 then
                Continue Bool.false
            else
                chunks = List.chunks_of(digits, chunk_size)
                unique_chunks = chunks |> Set.from_list
                if Set.len(unique_chunks) == 1 && List.len(chunks) >= 2 then
                    Break Bool.true
                else
                    Continue Bool.false,
    )

expect is_invalid(1212)
expect is_invalid(11)
expect is_invalid(22)
expect !is_invalid(1234)
expect !is_invalid(123)
expect is_invalid(999)
expect is_invalid(565656)

sum_invalid : Range -> U64
sum_invalid = |range|
    nums = List.range({ start: At range.start, end: At range.end })
    invalids = List.keep_if(nums, is_invalid)
    # dbg {range, invalids}
    invalids |> List.sum

expect sum_invalid({ start: 11, end: 22 }) == 33
expect sum_invalid({ start: 95, end: 115 }) == 99 + 111

sum_all_invalid : List Range -> U64
sum_all_invalid = |ranges|
    ranges |> List.map(sum_invalid) |> List.sum
