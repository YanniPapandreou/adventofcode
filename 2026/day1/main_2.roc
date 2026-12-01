# import "example.txt" as input : Str
import "input_1.txt" as input : Str

main! = |_| {
	# echo!("Contents of input: ${input}\n")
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
	three_least_common = counts
		.to_list()
		.sort_by(|(_k, v)| v)
		.take_first(3)
		.map(|(k, _v)| k)
	answer : U64
	answer = three_least_common.iter().product()?
	echo!("Answer is:\n${answer.to_str()}\n")
	Ok({})
}
