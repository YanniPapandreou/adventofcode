app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import Utils exposing [parse_input]
import Geometry exposing [get_boundary, get_interior, build_validity_grid, build_prefix_grid, compute_pairwise_areas, get_largest_valid_area]
import Compression exposing [compress_coords, compress_point, reverse_coord_map]
import pf.Stdout
import "input" as input : Str

main! = |_args|
    points = parse_input(input)
    (x_map, y_map) = compress_coords(points)
    x_rev = reverse_coord_map(x_map)
    y_rev = reverse_coord_map(y_map)
    compressed_points = points |> List.map(|pt| compress_point(pt, x_map, y_map))
    compressed_boundary = get_boundary(compressed_points)
    compressed_interior = get_interior(compressed_boundary)
    validity_grid = build_validity_grid(compressed_boundary, compressed_interior)
    prefix_grid = build_prefix_grid(validity_grid)
    pairwise_areas = compute_pairwise_areas(compressed_points, x_rev, y_rev)
    largest_area = get_largest_valid_area(pairwise_areas, compressed_points, prefix_grid)
    Stdout.line!("The largest area is ${Num.to_str(largest_area)}")

expect
    points = parse_input(input)
    boundary = get_boundary(points)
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
