import "input.txt" as input : Str

main! = |_| {
	values = input
		|>
		Str.trim
		|>
		Str.split_on("\n")
	nums : List(U64)
	nums = values.map_try(U64.from_str)?
	counts : Dict(U64, U64)
	counts = nums.fold(
		Dict.empty(),
		|cnts, n| {
			cnts.update(
				n,
				|possible_value| match possible_value {
					Err(Missing) => Ok(1)
					Ok(count) => Ok(count + 1)
				},
			)
		},
	)

	# sorted counts in ascending order
	sorted_counts = counts.to_list().sort_by(|(_k, v)| v)

	ans1 = sorted_counts
		.take_last(3)
		.map(|(k, _v)| k)
		.iter().product()?

	ans2 = sorted_counts
		.take_first(3)
		.map(|(k, _v)| k)
		.iter().product()?

	echo!("Answer to problem 1 is:\n${ans1.to_str()}\n")
	echo!("Answer to problem 2 is:\n${ans2.to_str()}\n")
	Ok({})
}
