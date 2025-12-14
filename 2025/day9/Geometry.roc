module [
    get_boundary,
    get_interior,
    build_validity_grid,
    build_prefix_grid,
    compute_pairwise_areas,
    get_largest_valid_area,
    draw_points,
]

import Types exposing [
    Point,
    Points,
    Boundary,
    Interior,
    Grid,
    RectangleCorners,
    Rectangle,
    PairwiseAreaEntry,
    PairwiseAreas,
    CoordMap,
]

import Compression exposing [decompress_point]

get_boundary : Points -> Boundary
get_boundary = |points|
    n = List.len(points)
    List.range({ start: At 0, end: Before n })
    |> List.join_map(
        |i|
            pt1 = List.get(points, i)
            pt2 = List.get(points, (i + 1) % n)
            when (pt1, pt2) is
                (Ok a, Ok b) ->
                    if a.x == b.x then
                        List.range({ start: At Num.min(a.y, b.y), end: At Num.max(a.y, b.y) }) |> List.map(|y| { x: a.x, y })
                    else if a.y == b.y then
                        List.range({ start: At Num.min(a.x, b.x), end: At Num.max(a.x, b.x) }) |> List.map(|x| { x, y: a.y })
                    else
                        crash "get_boundary: points must be aligned either horizontally or vertically"

                _ -> crash "get_boundary: index out of bounds",
    )
    |> Set.from_list

# norm : Boundary -> Points
# norm = |boundary|
#     boundary
#     |> Set.to_list
#     |> List.sort_with(
#         |p1, p2|
#             if p1.x < p2.x then
#                 LT
#             else if p1.x == p2.x and p1.y < p2.y then
#                 LT
#             else if p1.x == p2.x and p1.y == p2.y then
#                 EQ
#             else
#                 GT,
#     )

get_interior : Boundary -> Set Point
get_interior = |boundary|
    # Group boundary points by y coordinate
    y_to_xs =
        boundary
        |> Set.to_list
        |> List.walk(
            Dict.empty({}),
            |dict, { x, y }|
                xs = Dict.get(dict, y) |> Result.with_default([])
                Dict.insert(dict, y, List.append(xs, x)),
        )

    # For each y, fill between min and max x (exclusive)
    Dict.to_list(y_to_xs)
    |> List.join_map(
        |(y, xs)|
            xs_sorted = List.sort_asc(xs)
            when xs_sorted is
                [] -> []
                [_x] -> [] # single-point row, no interior
                [x1, x2] if x2 - x1 > 1 -> List.range({ start: At (x1 + 1), end: Before x2 }) |> List.map(|x| { x, y })
                [x1, .., x2] ->
                    seg = List.range({ start: At x1, end: At x2 }) |> Set.from_list
                    Set.difference(seg, Set.from_list(xs)) |> Set.to_list |> List.map(|x| { x, y }),
    )
    |> Set.from_list

build_validity_grid : Boundary, Interior -> Grid
build_validity_grid = |boundary, interior|
    all_points = Set.union(boundary, interior)
    xs = all_points |> Set.to_list |> List.map(.x)
    ys = all_points |> Set.to_list |> List.map(.y)
    w = List.max(xs) |> Result.with_default(0) |> Num.add(1) |> Num.to_u64
    h = List.max(ys) |> Result.with_default(0) |> Num.add(1) |> Num.to_u64
    # Initialize grid with zeros
    grid = List.repeat(List.repeat(0, w), h)
    # Set 1 for each interior/boundary point
    valid_grid =
        all_points
        |> Set.to_list
        |> List.walk(
            grid,
            |g, { x, y }|
                List.update(g, Num.to_u64(y), |row| List.update(row, Num.to_u64(x), |_| 1)),
        )
    { width: w, height: h, grid: valid_grid }

build_prefix_grid : Grid -> Grid
build_prefix_grid = |{ width: w, height: h, grid: grid }|
    # Build prefix sum grid row by row, column by column
    prefix_grid =
        List.range({ start: At 0, end: Before h })
        |> List.walk(
            [],
            |acc_rows, y|
                row =
                    List.range({ start: At 0, end: Before w })
                    |> List.walk(
                        [],
                        |acc_row, x|
                            v = List.get(List.get(grid, y) |> Result.with_default([]), x) |> Result.with_default(0)

                            # Get prefix sums from already computed cells
                            top = if y > 0 then
                                List.get(acc_rows, y - 1)
                                |> Result.with_default([])
                                |> List.get(x)
                                |> Result.with_default(0)
                            else
                                0
                            left = if x > 0 then
                                List.get(acc_row, x - 1) |> Result.with_default(0)
                            else
                                0

                            diag = if x > 0 and y > 0 then
                                List.get(acc_rows, y - 1)
                                |> Result.with_default([])
                                |> List.get(x - 1)
                                |> Result.with_default(0)
                            else
                                0
                            prefix_val = v + top + left - diag
                            List.append(acc_row, prefix_val),
                    )
                List.append(acc_rows, row),
        )
    { width: w, height: h, grid: prefix_grid }

rectangle_corners_to_rectangle : RectangleCorners -> Rectangle
rectangle_corners_to_rectangle = |({ x: x1, y: y1 }, { x: x2, y: y2 })|
    upper_left = { x: List.min([x1, x2]) |> Result.with_default(0), y: List.min([y1, y2]) |> Result.with_default(0) }
    lower_right = { x: List.max([x1, x2]) |> Result.with_default(0), y: List.max([y1, y2]) |> Result.with_default(0) }
    { upper_left, lower_right }

get_grid_entry : Grid, I64, I64 -> I64
get_grid_entry = |{ width: _w, height: _h, grid }, x, y|
    if x < 0 or y < 0 then
        0
    else
        row = List.get(grid, Num.to_u64(y)) |> Result.with_default([])
        List.get(row, Num.to_u64(x)) |> Result.with_default(0)

get_sum_in_rect : Rectangle, Grid -> I64
get_sum_in_rect = |{ upper_left: { x: x1, y: y1 }, lower_right: { x: x2, y: y2 } }, prefix_grid|
    a = get_grid_entry(prefix_grid, x2, y2)
    b = get_grid_entry(prefix_grid, x1 - 1, y2)
    c = get_grid_entry(prefix_grid, x2, y1 - 1)
    d = get_grid_entry(prefix_grid, x1 - 1, y1 - 1)
    sum = a - b - c + d
    sum

compute_area : Point, Point -> U64
compute_area = |p1, p2|
    dx = Num.abs(p1.x - p2.x) + 1
    dy = Num.abs(p1.y - p2.y) + 1
    area = dx * dy
    Num.to_u64(area)

pairwise_entry_to_corners : PairwiseAreaEntry, Points -> RectangleCorners
pairwise_entry_to_corners = |{ id1, id2, area: _ }, points|
    pt1 = List.get(points, id1)
    pt2 = List.get(points, id2)
    when (pt1, pt2) is
        (Ok p1, Ok p2) -> (p1, p2)
        _ -> crash "pairwise_entry_to_str: index out of bounds"

pairwise_entry_to_rect : PairwiseAreaEntry, Points -> Rectangle
pairwise_entry_to_rect = |entry, points|
    corners = pairwise_entry_to_corners(entry, points)
    rectangle_corners_to_rectangle(corners)

entry_is_valid : PairwiseAreaEntry, Points, Grid -> Bool
entry_is_valid = |entry, points, { width: w, height: h, grid: prefix }|
    rect = pairwise_entry_to_rect(entry, points)
    sum_in_rect = get_sum_in_rect(rect, { width: w, height: h, grid: prefix })
    area = compute_area(rect.upper_left, rect.lower_right)
    if sum_in_rect < 0 then
        Bool.false
    else
        Num.to_u64(sum_in_rect) == area

compute_pairwise_areas : Points, CoordMap, CoordMap -> PairwiseAreas
compute_pairwise_areas = |compressed_points, x_rev, y_rev|
    n = List.len(compressed_points)
    List.range({ start: At 0, end: Before n })
    |> List.join_map(
        |i|
            List.range({ start: At (i + 1), end: Before n })
            |> List.map(
                |j|
                    cpt1 = List.get(compressed_points, i)
                    cpt2 = List.get(compressed_points, j)
                    when (cpt1, cpt2) is
                        (Ok cp1, Ok cp2) ->
                            p1 = decompress_point(cp1, x_rev, y_rev)
                            p2 = decompress_point(cp2, x_rev, y_rev)
                            { id1: i, id2: j, area: compute_area(p1, p2) }

                        _ -> crash "Compute pairwise areas: index out of bounds",
            ),
    )

get_largest_valid_area : PairwiseAreas, Points, Grid -> U64
get_largest_valid_area = |pairwise_areas, points, prefix_grid|
    pairwise_areas
    |> List.walk(
        0,
        |max_area, entry|
            if entry.area > max_area and entry_is_valid(entry, points, prefix_grid) then
                entry.area
            else
                max_area,
    )

draw_points : Points -> Str
draw_points = |points|
    xs = points |> List.map(.x) |> Set.from_list
    ys = points |> List.map(.y) |> Set.from_list
    max_x = xs |> Set.to_list |> List.max |> Result.with_default(9) |> Num.to_u64
    max_y = ys |> Set.to_list |> List.max |> Result.with_default(9) |> Num.to_u64
    empty_row = List.repeat('.', max_x + 1)
    rows =
        ys
        |> Set.walk(
            Dict.empty({}),
            |state, y|
                pts = List.keep_if(points, |pt| pt.y == y)
                row =
                    pts
                    |> List.walk(
                        empty_row,
                        |r, pt|
                            r |> List.set(Num.to_u64(pt.x), 'o'),
                    )
                Dict.insert(state, y, Str.from_utf8_lossy(row)),
        )
    empty_line = Str.from_utf8_lossy(empty_row)
    empty_grid = List.repeat(empty_line, max_y + 1)
    rows
    |> Dict.walk(
        empty_grid,
        |grid, y, line|
            grid |> List.set(Num.to_u64(y), line),
    )
    |> Str.join_with("\n")
