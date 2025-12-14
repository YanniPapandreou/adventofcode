module [parse_input]

import Types exposing [Point, Points]

parse_input : Str -> Points
parse_input = |in|
    in
    |> Str.trim
    |> Str.split_on("\n")
    |> List.map(parse_line)

parse_num_str : Str -> Result I64 _
parse_num_str = |s| Str.to_i64(s)

parse_num_strs : List Str -> Point
parse_num_strs = |num_strs|
    when List.map_try(num_strs, parse_num_str) is
        Ok [x, y] -> { x, y }
        Ok _ -> crash "Expected exactly two number strings"
        Err _ -> crash "Failed to parse number strings"

parse_line : Str -> Point
parse_line = |s|
    s |> Str.trim |> Str.split_on(",") |> parse_num_strs
