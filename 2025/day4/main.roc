app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

Value : U8
Row : List Value
Grid : List Row
Point : (U64, U64)
Direction : (I64, I64)

directions : List Direction
directions = [
    (0, 1),
    (0, -1),
    (1, 0),
    (-1, 0),
    (-1, 1),
    (1, -1),
    (1, 1),
    (-1, -1),
]

main! = |_args|
    initial_state = { count: 0, grid: get_grid(input), continue: Bool.true }
    final_state = solve(initial_state)
    Stdout.line!("The result is: ${Num.to_str(final_state.count)}")

get_grid : Str -> Grid
get_grid = |in| in |> Str.trim |> Str.split_on("\n") |> List.map(get_row)

get_row : Str -> Row
get_row = |line| line |> Str.trim |> Str.to_utf8

get_dims : Grid -> { n_rows : U64, n_cols : U64 }
get_dims = |grid|
    when grid is
        [] -> { n_rows: 0, n_cols: 0 }
        [row, ..] -> { n_rows: List.len(grid), n_cols: List.len(row) }

point_is_valid : (I64, I64), Grid -> Bool
point_is_valid = |(i, j), grid|
    { n_rows, n_cols } = get_dims(grid)
    i >= 0 and j >= 0 and i < Num.to_i64(n_rows) and j < Num.to_i64(n_cols)

get_neighbors : Point, Grid -> List Point
get_neighbors = |(i, j), grid|
    directions
    |> List.map(
        |dir|
            (Num.to_i64(i) + dir.0, Num.to_i64(j) + dir.1),
    )
    |> List.keep_if(|pt| point_is_valid(pt, grid))
    |> List.map(|pt| (Num.to_u64(pt.0), Num.to_u64(pt.1)))

expect
    grid = get_grid(input)
    func_out = get_neighbors((0, 0), grid)
    Set.from_list(func_out) == Set.from_list([(0, 1), (1, 0), (1, 1)])
expect
    grid = get_grid(input)
    func_out = get_neighbors((0, 1), grid)
    Set.from_list(func_out) == Set.from_list([(0, 2), (0, 0), (1, 1), (1, 0), (1, 2)])
expect
    grid = get_grid(input)
    func_out = get_neighbors((9, 9), grid)
    Set.from_list(func_out) == Set.from_list([(9, 8), (8, 9), (8, 8)])
expect
    grid = get_grid(input)
    func_out = get_neighbors((9, 9), grid)
    Set.from_list(func_out) == Set.from_list([(9, 8), (8, 9), (8, 8)])
expect
    grid = get_grid(input)
    func_out = get_neighbors((5, 5), grid)
    Set.from_list(func_out) == Set.from_list([(5, 4), (4, 5), (6, 5), (5, 6), (6, 6), (4, 4), (6, 4), (4, 6)])

get_value : Point, Grid -> Result Value _
get_value = |(x, y), grid|
    row = List.get(grid, x)?
    List.get(row, y)

process_point : Point, Value, Grid -> Result I64 _
process_point = |pt, val, grid|
    nghs = get_neighbors(pt, grid)
    # dbg {pt, nghs, val}
    when val is
        '.' -> Ok (-1)
        '@' ->
            nghs
            |> List.walk(
                0,
                |state, ngh|
                    when get_value(ngh, grid) is
                        Ok '.' -> state
                        Ok '@' -> state + 1
                        _ -> state,
            )
            |> Ok

        _ -> Err InvalidValue

transform_row : Row, U64, Grid -> Row
transform_row = |row, x, grid|
    row
    |> List.map_with_index(
        |v, y|
            count = process_point((x, y), v, grid)
            when count is
                Ok -1 -> '.'
                Ok n if n >= 0 and n < 4 -> 'x'
                Ok _ -> '@'
                Err InvalidValue -> crash "Invalid row at index ${Num.to_str(x)}",
    )

transform_grid : Grid -> Grid
transform_grid = |grid| grid |> List.map_with_index(|row, x| transform_row(row, x, grid))

count_in_row : Row -> U64
count_in_row = |row| row |> List.keep_if(|v| v == 'x') |> List.len

row_to_str : Row -> Str
row_to_str = |row| Str.from_utf8_lossy(row)

grid_to_str : Grid -> Str
grid_to_str = |grid|
    grid
    |> List.map(row_to_str)
    |> Str.join_with("\n")

expect
    grid = get_grid(input)
    func_out = grid_to_str(grid)
    Str.trim(func_out) == Str.trim(input)

State : { count: U64, grid: Grid, continue: Bool }

step : State -> State
step = |{ count, grid, continue }|
    if continue then
        transformed = transform_grid(grid)
        count_update = List.walk(transformed, 0, |state, row| state + count_in_row(row))
        new_count = count + count_update
        new_grid = transformed |> grid_to_str |> Str.replace_each("x", ".") |> get_grid
        { count: new_count, grid: new_grid, continue: count_update > 0 }
        # { count: new_count, grid: new_grid, continue: Bool.false }
    else
        { count, grid, continue: Bool.false }

solve: State -> State
solve = |state|
    if state.continue then
        solve(step(state))
    else
        state
