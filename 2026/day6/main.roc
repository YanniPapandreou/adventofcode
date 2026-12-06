import "input.txt" as problem_input : Str

AdjList : Dict(U64, Set(U64))

Degs : Dict(U64, U64)

parse_input : Str -> Try(AdjList, _)
parse_input = |input| {
	input
		|>
		Str.trim
		|> Str.split_on("\n")
		|> List.fold_try(
			Dict.empty(),
			|adj, line| {
				match line {
					"${node_str}-${nums_str}" => {
						node = U64.from_str(node_str)?
						nums = List.map_try(Str.split_on(nums_str, ","), U64.from_str).map_ok(|ns| Set.from_list(ns))?
						tmp = adj.update(
							node,
							|entry| match entry {
								Ok(nodes) => Ok(Set.union(nodes, nums))
								Err(Missing) => Ok(nums)
							},
						)
						nums.fold(
							tmp,
							|state, num| state.update(
								num,
								|entry| match entry {
									Ok(nghs) => Ok(nghs.insert(node))
									Err(Missing) => Ok(Set.from_list([node]))
								},
							),
						)
							|> Ok
					}
					_ => Err(InvalidInput)
				}
			},
		)
}

expect parse_input(
	\\7-8
	\\6-9,8
	\\1-4,6
	\\5-7,6,2
	\\9-2,4
	\\3-1
	\\8-3
) == Ok(
	Dict.from_list([
		(1, Set.from_list([3, 4, 6])),
		(2, Set.from_list([5, 9])),
		(3, Set.from_list([1, 8])),
		(4, Set.from_list([1, 9])),
		(5, Set.from_list([2, 6, 7])),
		(6, Set.from_list([1, 5, 8, 9])),
		(7, Set.from_list([5, 8])),
		(8, Set.from_list([3, 6, 7])),
		(9, Set.from_list([2, 4, 6])),
	]),
)

compute_degs : AdjList -> Degs
compute_degs = |adj| adj.map(|_k, v| v.len())

part1 : Str -> Try(U64, _)
part1 = |_| {
	Ok(42)
}

expect part1(
	\\7-8
	\\6-9,8
	\\1-4,6
	\\5-7,6,2
	\\9-2,4
	\\3-1
	\\8-3
) == Ok(6)

main! = |_| {
	echo!("Hi\n")
	Ok({})
}
