import "input.txt" as problem_input : Str

main! = |_| {
	ans1 = part1(problem_input)?
	echo!("Answer for part 1 is: ${ans1.to_str()}\n")
	ans2 = part2(problem_input)?
	echo!("Answer for part 2 is: ${ans2.to_str()}")
	Ok({})
}

part1 : Str -> Try(U64, _)
part1 = |input| {
	program = Str.trim(input)
	# initial dp hashmap - total possible combinations are 6 x 6
	dp_init : Dict((U8, U8), U64)
	dp_init = Dict.with_capacity(36)
	init_state = { curr: 'r', dp: dp_init, dist: 0.U64 }
	program.to_utf8().fold_try(
		init_state,
		|{ curr, dp, dist }, dest| {
			# update the dp hashmap
			new_dp = dp.update(
				(curr, dest),
				|possible_disp| match possible_disp {
					Err(Missing) => Ok(disp(curr, dest) ?? crash "impossible state")
					Ok(d) => Ok(d)
				},
			)
			new_dist = dist + new_dp.get((curr, dest))?
			Ok({ curr: dest, dp: new_dp, dist: new_dist })
		},
	).map_ok(|{ curr: _, dp: _, dist }| dist)
}

expect part1("obbvb") == Ok(16)
expect part1("roygbv") == Ok(11)
expect part1("vbgyor") == Ok(30)
expect part1("vvvvvv") == Ok(35)

cycle : List(U8), U64 -> List(U8)
cycle = |xs, shift| {
	len = xs.len()
	xs.drop_first(shift % len).concat(xs.take_first(shift % len))
}

expect cycle([1, 2, 3, 4, 5], 1) == [2, 3, 4, 5, 1]
expect cycle([1, 2, 3, 4, 5], 2) == [3, 4, 5, 1, 2]
expect cycle([1, 2, 3, 4, 5], 3) == [4, 5, 1, 2, 3]
expect cycle([1, 2, 3, 4, 5], 4) == [5, 1, 2, 3, 4]
expect cycle([1, 2, 3, 4, 5], 5) == [1, 2, 3, 4, 5]
expect cycle([1, 2, 3, 4, 5], 6) == [2, 3, 4, 5, 1]
expect cycle([1, 2, 3, 4, 5], 7) == [3, 4, 5, 1, 2]
expect cycle([1, 2, 3, 4, 5], 8) == [4, 5, 1, 2, 3]
expect cycle([1, 2, 3, 4, 5], 9) == [5, 1, 2, 3, 4]
expect cycle([1, 2, 3, 4, 5], 10) == [1, 2, 3, 4, 5]

waypoints : List(U8)
waypoints = ['r', 'o', 'y', 'g', 'b', 'v']

# displacement needed to go to dest starting at curr
disp : U8, U8 -> Try(U64, _)
disp = |curr, dest| {
	curr_ind = waypoints.find_first_index(|wp| wp == curr)?
	arr = cycle(waypoints, curr_ind + 1)
	Ok(arr.find_first_index(|wp| wp == dest)? + 1)
}

expect disp('r', 'o') == Ok(1)
expect disp('o', 'b') == Ok(3)
expect disp('b', 'b') == Ok(6)
expect disp('v', 'b') == Ok(5)

part2 : Str -> Try(U64, _)
part2 = |input| {
	program = Str.trim(input)
	vals = program.to_utf8()
	remaining = get_counts_dict(vals)
	dp_init : Dict((U8, Set(U8)), Choice)
	dp_init = Dict.empty()
	init_state = { curr: 'r', counts: remaining, dp: dp_init, dist: 0.U64 }
	vals.fold_try(
		init_state,
		|{ curr, counts, dp, dist }, _| {
			choices = counts.keys() |> Set.from_list
			# update the dp hashmap
			new_dp = dp.update(
				(curr, choices),
				|possible_choice| match possible_choice {
					Err(Missing) => Ok(max_disp(curr, choices) ?? crash "not possible")
					Ok(choice) => Ok(choice)
				},
			)
			new_choice = new_dp.get((curr, choices))?
			new_dest = new_choice.dest
			new_dist = dist + new_choice.dist
			new_counts = counts.update(
				new_dest,
				|entry| match entry {
					Err(Missing) => crash "shouldn't happen"
					Ok(cnt) => {
						if cnt == 1 {
							Err(Missing)
						} else {
							Ok(cnt - 1)
						}
					}
				},
			)
			Ok({ curr: new_dest, counts: new_counts, dp: new_dp, dist: new_dist })
		},
	).map_ok(|res| res.dist)
}

expect part2("rybryb") == Ok(32)
expect part2("vrvbvg") == Ok(33)
expect part2("groovyyoyo") == Ok(55)
expect part2("roygbvroygbvroygbv") == Ok(103)

Choice := { dest : U8, dist : U64 }

max_disp : U8, Set(U8) -> Try(Choice, _)
max_disp = |curr, choices| {
	if choices.contains(curr) {
		return Ok({ dest: curr, dist: 6 })
	}
	curr_ind = waypoints.find_first_index(|wp| wp == curr)?
	arr = cycle(waypoints, curr_ind + 1)
	largest_poss = arr.drop_last(1).rev().fold_until(
		5.U64,
		|dist, dest| {
			if choices.contains(dest) {
				Break(dist)
			} else {
				Continue(dist - 1)
			}
		},
	)
	Ok({ dest: arr.get(largest_poss - 1)?, dist: largest_poss })
}

expect max_disp('r', Set.from_list(['r', 'o']))?.dist == 6
expect max_disp('r', Set.from_list(['r', 'o']))?.dest == 'r'
expect max_disp('r', Set.from_list(['y', 'b']))?.dist == 4
expect max_disp('r', Set.from_list(['y', 'b']))?.dest == 'b'

get_counts_dict : List(a) -> Dict(a, U64) where [a.to_hash : _, a.is_eq : _]
get_counts_dict = |items| {
	items.fold(
		Dict.empty(),
		|cnts, item| cnts.update(
			item,
			|entry| Ok(entry.ok_or(0) + 1),
		),
	)
}

expect get_counts_dict([1, 1, 2, 3, 3]) == Dict.from_list([(1, 2), (2, 1), (3, 2)])
expect get_counts_dict(['r', 'y', 'b', 'r', 'y', 'b']) == Dict.from_list([('r', 2), ('y', 2), ('b', 2)])
