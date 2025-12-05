app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

Range : { start : U64, end : U64 }
Ingredient : U64
DataBase : { ranges : List Range, ingredients : List Ingredient }

main! = |_args|
    database = parse_input(input)
    # count = count_fresh_ingredients(database)
    count = count_possible(database)
    Stdout.line!("Number of fresh ingredients: ${Num.to_str(count)}")

parse_input : Str -> DataBase
parse_input = |in|
    lines = in |> Str.trim |> Str.split_on("\n")
    lists = lines |> List.split_on("")
    when lists is
        [rngs, ings] -> { ranges: List.map(rngs, parse_range), ingredients: List.map(ings, parse_ingredient) }
        _ -> crash "Invalid input"

parse_range : Str -> Range
parse_range = |rng|
    parts = rng |> Str.split_on("-")
    when parts is
        [s, e] ->
            when (Str.to_u64(s), Str.to_u64(e)) is
                (Ok s_, Ok e_) if s_ <= e_ -> { start: s_, end: e_ }
                _ -> crash "Invalid range: ${rng}"

        _ -> crash "Invalid range: ${rng}"

parse_ingredient : Str -> Ingredient
parse_ingredient = |ing|
    when Str.to_u64(ing) is
        Ok id -> id
        Err _ -> crash "Invalid ingredient: ${ing}"

expect
    func_out = parse_range("3-5")
    func_out == { start: 3, end: 5 }
expect
    func_out = parse_range("13-15")
    func_out == { start: 13, end: 15 }
expect
    func_out = parse_range("3-3")
    func_out == { start: 3, end: 3 }
expect
    func_out = parse_ingredient("42")
    func_out == 42
expect
    func_out = parse_ingredient("1")
    func_out == 1

ingredient_in_range : Ingredient, Range -> Bool
ingredient_in_range = |ing, rng| ing >= rng.start and ing <= rng.end

expect
    func_out = ingredient_in_range(5, { start: 3, end: 7 })
    func_out == Bool.true
expect
    func_out = ingredient_in_range(5, { start: 5, end: 5 })
    func_out == Bool.true
expect
    func_out = ingredient_in_range(5, { start: 10, end: 11 })
    func_out == Bool.false

ingredient_is_fresh : Ingredient, List Range -> Bool
ingredient_is_fresh = |ing, rngs|
    List.any(rngs, |rng| ingredient_in_range(ing, rng))

expect
    func_out = ingredient_is_fresh(5, [{ start: 3, end: 7 }, { start: 10, end: 15 }])
    func_out == Bool.true
expect
    func_out = ingredient_is_fresh(5, [{ start: 30, end: 70 }, { start: 10, end: 15 }])
    func_out == Bool.false

count_fresh_ingredients : DataBase -> U64
count_fresh_ingredients = |db|
    fresh_ingredients = db.ingredients |> List.keep_if(|ing| ingredient_is_fresh(ing, db.ranges))
    List.len(fresh_ingredients)

simplify_ranges : List Range -> List Range
simplify_ranges = |rngs|
    rngs |> sort_ranges |> List.walk([], update)

sort_ranges : List Range -> List Range
sort_ranges = |rngs|
    rngs
    |> List.sort_with(
        |r1, r2|
            if r1.start < r2.start then
                LT
            else if r1.start == r2.start and r1.end < r2.end then
                LT
            else if r1.start == r2.start and r1.end == r2.end then
                EQ
            else
                GT,
    )

expect
    rngs = [{ start: 3, end: 5 }, { start: 10, end: 14 }, { start: 16, end: 20 }, { start: 12, end: 18 }]
    func_out = sort_ranges(rngs)
    func_out == [{ start: 3, end: 5 }, { start: 10, end: 14 }, { start: 12, end: 18 }, { start: 16, end: 20 }]

update : List Range, Range -> List Range
update = |output, rng|
    when output is
        [] -> [rng]
        [.., last_range] if rng.start > last_range.end + 1 -> List.append(output, rng)
        [.. as rest, last_range] -> List.append(rest, { start: last_range.start, end: Num.max(last_range.end, rng.end) })

expect
    rngs = [{ start: 3, end: 5 }, { start: 10, end: 14 }, { start: 16, end: 20 }, { start: 12, end: 18 }]
    func_out = simplify_ranges(rngs)
    func_out == [{ start: 3, end: 5 }, { start: 10, end: 20 }]

count_possible_in_range : Range -> U64
count_possible_in_range = |rng| rng.end - rng.start + 1

count_possible : DataBase -> U64
count_possible = |db|
    db.ranges |> simplify_ranges |> List.walk(0, |count, rng| count + count_possible_in_range(rng))
