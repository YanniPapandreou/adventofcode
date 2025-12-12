app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "example" as input : Str

Point : { x : I64, y : I64 }
Points : List Point
Boundary : Set Point
Interior : Set Point
PairwiseAreaEntry : { id1 : U64, id2 : U64, area : U64 }
PairwiseAreas : List PairwiseAreaEntry

main! = |_args|
    points = parse_input(input)
    pairwise_areas = compute_pairwise_areas(points)
    largest_area = get_largest_valid_area(pairwise_areas, points)
    Stdout.line!("Larget area is: ${Num.to_str(largest_area)}")

compute_area : Point, Point -> U64
compute_area = |p1, p2|
    dx = Num.abs(p1.x - p2.x) + 1
    dy = Num.abs(p1.y - p2.y) + 1
    area = dx * dy
    Num.to_u64(area)

compute_pairwise_areas : Points -> PairwiseAreas
compute_pairwise_areas = |points|
    n = List.len(points)
    List.range({ start: At 0, end: Before n })
    |> List.join_map(
        |i|
            List.range({ start: At (i + 1), end: Before n })
            |> List.map(
                |j|
                    pt1 = List.get(points, i)
                    pt2 = List.get(points, j)
                    when (pt1, pt2) is
                        (Ok p1, Ok p2) -> { id1: i, id2: j, area: compute_area(p1, p2) }
                        _ -> crash "Compute pairwise areas: index out of bounds",
            ),
    )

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
        Ok _ -> crash "Expected exactly three number strings"
        Err _ -> crash "Failed to parse number strings"

parse_line : Str -> Point
parse_line = |s|
    s |> Str.trim |> Str.split_on(",") |> parse_num_strs

sort_pairwise_areas : PairwiseAreas -> PairwiseAreas
sort_pairwise_areas = |pairwise_areas|
    pairwise_areas
    |> List.sort_with(
        |{ id1: _, id2: _, area: a1 }, { id1: _, id2: _, area: a2 }|
            if a1 < a2 then
                LT
            else if a1 > a2 then
                GT
            else
                EQ,
    )

pairwise_entry_to_points : PairwiseAreaEntry, Points -> Points
pairwise_entry_to_points = |{ id1, id2, area: _ }, points|
    pt1 = List.get(points, id1)
    pt2 = List.get(points, id2)
    when (pt1, pt2) is
        (Ok p1, Ok p2) -> [p1, p2]
        _ -> crash "pairwise_entry_to_str: index out of bounds"

get_largest_area : PairwiseAreas -> U64
get_largest_area = |pairwise_areas|
    largest = pairwise_areas |> sort_pairwise_areas |> List.last
    when largest is
        Ok entry -> entry.area
        Err _ -> crash "get_largest_area: no areas found"

find_points_horizontally : Point, Points -> Points
find_points_horizontally = |start, points|
    points |> List.keep_if(|pt| pt.y == start.y)

find_points_vertically : Point, Points -> Points
find_points_vertically = |start, points|
    points |> List.keep_if(|pt| pt.x == start.x)

expect
    func_out = find_points_horizontally({ x: 3, y: 1 }, [{ x: 4, y: 2 }, { x: 4, y: 1 }, { x: 2, y: 1 }])
    func_out == [{ x: 4, y: 1 }, { x: 2, y: 1 }]
expect
    func_out = find_points_vertically({ x: 3, y: 1 }, [{ x: 4, y: 2 }, { x: 4, y: 1 }, { x: 3, y: 10 }])
    func_out == [{ x: 3, y: 10 }]

form_horizontal_segment : Point, Point -> Result Points _
form_horizontal_segment = |{ x: x1, y: y1 }, { x: x2, y: y2 }|
    if y1 != y2 then
        Err NotHorizontal
    else
        List.range({ start: At x1, end: At x2 }) |> List.map(|x| { x, y: y1 }) |> Ok

form_vertical_segment : Point, Point -> Result Points _
form_vertical_segment = |{ x: x1, y: y1 }, { x: x2, y: y2 }|
    if x1 != x2 then
        Err NotVertical
    else
        List.range({ start: At y1, end: At y2 }) |> List.map(|y| { x: x1, y }) |> Ok

expect
    func_out = form_horizontal_segment({ x: 1, y: 2 }, { x: 3, y: 2 })
    func_out == Ok [{ x: 1, y: 2 }, { x: 2, y: 2 }, { x: 3, y: 2 }]
expect
    func_out = form_vertical_segment({ x: 1, y: 1 }, { x: 1, y: 3 })
    func_out == Ok [{ x: 1, y: 1 }, { x: 1, y: 2 }, { x: 1, y: 3 }]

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
                        crash "points must be aligned horizontally or vertically"

                _ -> crash "Get boundary: index out of bounds",
    )
    |> Set.from_list

norm : Boundary -> Points
norm = |boundary|
    boundary
    |> Set.to_list
    |> List.sort_with(
        |p1, p2|
            if p1.x < p2.x then
                LT
            else if p1.x == p2.x and p1.y < p2.y then
                LT
            else if p1.x == p2.x and p1.y == p2.y then
                EQ
            else
                GT,
    )

expect
    boundary = get_boundary(parse_input(input))
    boundary
    == Set.from_list(
        [
            { x: 7, y: 1 },
            { x: 8, y: 1 },
            { x: 9, y: 1 },
            { x: 10, y: 1 },
            { x: 11, y: 1 },
            { x: 7, y: 2 },
            { x: 11, y: 2 },
            { x: 2, y: 3 },
            { x: 3, y: 3 },
            { x: 4, y: 3 },
            { x: 5, y: 3 },
            { x: 6, y: 3 },
            { x: 7, y: 3 },
            { x: 11, y: 3 },
            { x: 2, y: 4 },
            { x: 11, y: 4 },
            { x: 2, y: 5 },
            { x: 3, y: 5 },
            { x: 4, y: 5 },
            { x: 5, y: 5 },
            { x: 6, y: 5 },
            { x: 7, y: 5 },
            { x: 8, y: 5 },
            { x: 9, y: 5 },
            { x: 11, y: 5 },
            { x: 9, y: 6 },
            { x: 11, y: 6 },
            { x: 9, y: 7 },
            { x: 10, y: 7 },
            { x: 11, y: 7 },
        ],
    )

is_subset : Set a, Set a -> Bool
is_subset = |s1, s2|
    Set.len(Set.intersection(s1, s2)) == Set.len(s1)

in_boundary : Point, Boundary -> Bool
in_boundary = |point, boundary|
    if Set.contains(boundary, point) then
        Bool.true
    else
        normed_boundary = norm(boundary)
        max_boundary_x =
            when List.last(normed_boundary) is
                Ok pt -> pt.x
                Err _ -> crash "count_intersections: empty boundary"
        when form_horizontal_segment(point, { x: max_boundary_x + 1, y: point.y }) is
            Ok seg if List.len(seg) > 0 ->
                common = Set.intersection(Set.from_list(seg), boundary)
                if Set.len(common) >= 2 and is_subset(common, Set.from_list(seg)) then
                    Bool.false
                else
                    Set.len(common) % 2 == 1

            Ok _ -> Bool.false
            Err _ -> crash "count_intersections: failed to form horizontal segment"

expect
    boundary = get_boundary(parse_input(input))
    func_out = in_boundary({ x: 3, y: 8 }, boundary)
    func_out == Bool.false
expect
    boundary = get_boundary(parse_input(input))
    func_out = in_boundary({ x: 9, y: 6 }, boundary)
    func_out == Bool.true
expect
    boundary = get_boundary(parse_input(input))
    func_out = in_boundary({ x: 9, y: 3 }, boundary)
    func_out == Bool.true
expect
    boundary = get_boundary(parse_input(input))
    func_out = in_boundary({ x: 2, y: 1 }, boundary)
    func_out == Bool.false

flood_fill_inside : Boundary -> Interior
flood_fill_inside = |boundary|
    # find bounding box
    points = Set.to_list(boundary)
    min_x = List.min(List.map(points, .x)) |> Result.with_default(0)
    max_x = List.max(List.map(points, .x)) |> Result.with_default(0)
    min_y = List.min(List.map(points, .y)) |> Result.with_default(0)
    max_y = List.max(List.map(points, .y)) |> Result.with_default(0)

    # for each y, scane left-to-right
    List.range({ start: At min_y, end: At max_y })
    |> List.join_map(|y|
        List.range({ start: At min_x, end: At max_x }) |> List.walk({ inside: Bool.false, acc: [] }, |state, x|
            curr = { x, y }
            # if at a boundary, crossing - toggle "inside"
            if Set.contains(boundary, curr) then
                inside = !state.inside
                acc = state.acc
            else
                inside = state.inside
                if inside then
                    acc = List.append(state.acc, curr)
                else
                    acc = state.acc
            { inside, acc }
        ) |> .acc
    )




rectangle_is_valid : PairwiseAreaEntry, Points, Boundary -> Bool
rectangle_is_valid = |entry, points, boundary|
    opposites = pairwise_entry_to_points(entry, points)
    corners =
        when opposites is
            [{ x: x1, y: y1 }, { x: x2, y: y2 }] -> List.concat(opposites, [{ x: x1, y: y2 }, { x: x2, y: y1 }])
            _ -> crash "rectangle_is_valid: expected exactly two opposite points"
    corners |> List.all(|pt| pt |> in_boundary(boundary))

expect
    points = parse_input(input)
    boundary = get_boundary(points)
    func_out = rectangle_is_valid({ id1: 3, id2: 4, area: 3 }, points, boundary)
    func_out == Bool.true

expect
    points = parse_input(input)
    boundary = get_boundary(points)
    func_out = rectangle_is_valid({ id1: 5, id2: 1, area: 3 }, points, boundary)
    func_out == Bool.false

get_largest_valid_area : PairwiseAreas, Points -> U64
get_largest_valid_area = |pairwise_areas, points|
    boundary = get_boundary(points)
    valid_entries = pairwise_areas |> List.keep_if(|entry| entry |> rectangle_is_valid(points, boundary))
    get_largest_area(valid_entries)

