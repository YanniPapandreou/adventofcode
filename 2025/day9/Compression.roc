module [compress_coords, compress_point, decompress_point, reverse_coord_map]

import Types exposing [Point, Points, CoordMap]

compress_coords : Points -> (CoordMap, CoordMap)
compress_coords = |points|
    xs = points |> List.map(.x) |> Set.from_list |> Set.to_list |> List.sort_asc
    ys = points |> List.map(.y) |> Set.from_list |> Set.to_list |> List.sort_asc
    x_map = xs |> List.map_with_index(|x, i| (x, Num.to_i64(i))) |> Dict.from_list
    y_map = ys |> List.map_with_index(|y, i| (y, Num.to_i64(i))) |> Dict.from_list
    (x_map, y_map)

compress_point : Point, CoordMap, CoordMap -> Point
compress_point = |{ x, y }, x_map, y_map|
    { x: Dict.get(x_map, x) |> Result.with_default(0), y: Dict.get(y_map, y) |> Result.with_default(0) }

reverse_coord_map : CoordMap -> CoordMap
reverse_coord_map = |map|
    map |> Dict.to_list |> List.map(|(k, v)| (v, k)) |> Dict.from_list

decompress_point : Point, CoordMap, CoordMap -> Point
decompress_point = compress_point
