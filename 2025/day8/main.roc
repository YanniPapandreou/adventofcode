app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

Point : { x : I64, y : I64, z : I64 }
Points : List Point
PairwiseDistEntry : { id1 : U64, id2 : U64, dist : F64 }
PairwiseDists : List PairwiseDistEntry
Circuit : Set U64
Circuits : List Circuit

main! = |_args|
    points = parse_input(input)
    pairwise_dists = compute_pairwise_dists(points) |> sort_pairwise_dists
    last_connection = pairwise_dists |> join_until_complete(points)
    answer = last_connection |> pairwise_entry_to_points(points) |> List.walk(1, |acc, p| acc * p.x)
    Stdout.line!("Answer is: ${Num.to_str(answer)}")

compute_dist : Point, Point -> Frac *
compute_dist = |p1, p2|
    dx = p1.x - p2.x
    dy = p1.y - p2.y
    dz = p1.z - p2.z
    dSq = dx * dx + dy * dy + dz * dz
    Num.sqrt(Num.to_frac(dSq))

compute_pairwise_dists : Points -> PairwiseDists
compute_pairwise_dists = |points|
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
                        (Ok p1, Ok p2) -> { id1: i, id2: j, dist: compute_dist(p1, p2) }
                        _ -> crash "Compute pairwise dists: index out of bounds",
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
        Ok [x, y, z] -> { x, y, z }
        Ok _ -> crash "Expected exactly three number strings"
        Err _ -> crash "Failed to parse number strings"

parse_line : Str -> Point
parse_line = |s|
    s |> Str.trim |> Str.split_on(",") |> parse_num_strs

sort_pairwise_dists : PairwiseDists -> PairwiseDists
sort_pairwise_dists = |pairwise_dists|
    pairwise_dists
    |> List.sort_with(
        |{ id1: _, id2: _, dist: d1 }, { id1: _, id2: _, dist: d2 }|
            if d1 < d2 then
                LT
            else if d1 > d2 then
                GT
            else
                EQ,
    )

merge : Circuit, Circuit -> Circuits
merge = |c1, c2|
    common = Set.intersection(c1, c2)
    when Set.to_list(common) is
        [] -> [c1, c2]
        _ -> [Set.union(c1, c2)]

expect
    func_out = merge(Set.from_list([1, 2]), Set.from_list([2, 3]))
    func_out == [Set.from_list([1, 2, 3])]
expect
    func_out = merge(Set.from_list([1, 2, 3]), Set.from_list([3, 6]))
    func_out == [Set.from_list([1, 2, 3, 6])]
expect
    func_out = merge(Set.from_list([1, 2, 3, 6]), Set.from_list([4, 5]))
    func_out == [Set.from_list([1, 2, 3, 6]), Set.from_list([4, 5])]

norm : Circuits -> Circuits
norm = |lst| lst |> List.sort_with(|a, b| Num.compare(Set.len(a), Set.len(b)))

reduce_circuits : Circuits -> Circuits
reduce_circuits = |circuits|
    merge_one_pass = |sets|
        sets
        |> List.walk(
            [],
            |acc, set|
                { nonoverlap, overlap } =
                    acc
                    |> List.walk(
                        { nonoverlap: [], overlap: [] },
                        |state, s|
                            if Set.is_empty(Set.intersection(set, s)) then
                                { nonoverlap: List.append(state.nonoverlap, s), overlap: state.overlap }
                            else
                                { nonoverlap: state.nonoverlap, overlap: List.append(state.overlap, s) },
                    )
                merged = overlap |> List.walk(set, |acc_set, o| Set.union(acc_set, o))
                List.append(nonoverlap, merged),
        )

    fix = |prev|
        next = merge_one_pass(prev)
        if norm(prev) == norm(next) then next else fix(next)
    fix(circuits)

expect
    func_out = [[1, 2], [2, 3], [4, 5], [3, 6], [7, 8]] |> List.map(Set.from_list) |> reduce_circuits |> Set.from_list
    func_out == [[1, 2, 3, 6], [4, 5], [7, 8]] |> List.map(Set.from_list) |> Set.from_list
expect
    func_out = [[0, 19], [0, 7], [2, 13], [7, 19]] |> List.map(Set.from_list) |> reduce_circuits |> Set.from_list
    func_out == [[0, 7, 19], [2, 13]] |> List.map(Set.from_list) |> Set.from_list

pairwise_entry_to_circut : PairwiseDistEntry -> Circuit
pairwise_entry_to_circut = |{ id1, id2, dist: _ }| [id1, id2] |> List.sort_asc |> Set.from_list

pairwise_dists_to_circuits : PairwiseDists -> Circuits
pairwise_dists_to_circuits = |entries| entries |> List.map(pairwise_entry_to_circut)

join_n_shortest_connections : PairwiseDists, U64 -> Circuits
join_n_shortest_connections = |pairwise_dists, n|
    pairwise_dists
    |> sort_pairwise_dists
    |> pairwise_dists_to_circuits
    |> List.take_first(n)
    |> reduce_circuits

get_total : Circuits, U64 -> U64
get_total = |circuits, n|
    circuits |> norm |> List.reverse |> List.take_first(n) |> List.map(Set.len) |> List.product

# join_until_complete : PairwiseDists, Points -> PairwiseDistEntry
# join_until_complete = |pairwise_dists, points|
#     all_nodes = List.range({ start: At 0, end: Before List.len(points) }) |> Set.from_list
#     pairwise_dists
#     |> sort_pairwise_dists
#     |> List.walk_until(
#         { circuits: [], last_connection: { id1: 0, id2: 0, dist: 0.0 } },
#         |state, entry|
#             # dbg entry
#             circuit = pairwise_entry_to_circut(entry)
#             when state.circuits is
#                 [] -> Continue { circuits: [circuit], last_connection: entry }
#                 _ ->
#                     new_circuits = state.circuits |> List.append(circuit) |> reduce_circuits
#                     nodes = List.join_map(new_circuits, Set.to_list) |> Set.from_list
#                     if nodes == all_nodes then
#                         Break { circuits: new_circuits, last_connection: entry }
#                     else
#                         Continue { circuits: new_circuits, last_connection: entry },
#     )
#     |> .last_connection


join_until_complete : PairwiseDists, Points -> PairwiseDistEntry
join_until_complete = |pairwise_dists, points|
    n = List.len(points)
    # Each node starts as its own parent
    parents = List.range({ start: At 0, end: Before n }) |> List.walk(Dict.empty({}), |dict, idx| Dict.insert(dict, idx, idx))

    find_parent = |pts, node|
        when Dict.get(pts, node) is
            Ok(parent) ->
                if parent == node then
                    node
                else
                    find_parent(pts, parent)
            Err(_) -> node

    union = |pts, node_a, node_b|
        root_a = find_parent(pts, node_a)
        root_b = find_parent(pts, node_b)
        if root_a == root_b then
            pts
        else
            Dict.insert(pts, root_b, root_a)

    components = n
    answer = { id1: 0, id2: 0, dist: 0.0 }

    pairwise_dists
    |> sort_pairwise_dists
    |> List.walk_until(
        { parents: parents, components: components, last_connection: answer },
        |state, entry|
            root1 = find_parent(state.parents, entry.id1)
            root2 = find_parent(state.parents, entry.id2)
            if root1 == root2 then
                Continue(state)
            else
                new_parents = union(state.parents, entry.id1, entry.id2)
                new_components = state.components - 1
                if new_components == 1 then
                    Break({ parents: new_parents, components: new_components, last_connection: entry })
                else
                    Continue({ parents: new_parents, components: new_components, last_connection: entry }),
    )
    |> .last_connection



pairwise_entry_to_points : PairwiseDistEntry, Points -> Points
pairwise_entry_to_points = |{ id1, id2, dist: _ }, points|
    pt1 = List.get(points, id1)
    pt2 = List.get(points, id2)
    when (pt1, pt2) is
        (Ok p1, Ok p2) -> [p1, p2]
        _ -> crash "pairwise_entry_to_str: index out of bounds"
