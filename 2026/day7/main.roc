import "input.txt" as problem_input : Str

PointId : Str

Point : (I64, I64)

Delta : { dx : I64, dy : I64 }

Instruction : [At(Point), From(PointId, Delta), Between(PointId, PointId)]

Instructions : Dict(PointId, List(Instruction))

parse_instruction : Str -> Try({ id : PointId, instruction : Instruction }, _)
parse_instruction = |line| match line {
	"${id} is at ${x},${y}" => Ok({ id, instruction: At((I64.from_str(x)?, I64.from_str(y)?)) })
	"${id} is ${dx},${dy} from ${pt}" => Ok({ id, instruction: From(pt, { dx: I64.from_str(dx)?, dy: I64.from_str(dy)? }) })
	"${id} is between ${pt1} and ${pt2}" => Ok({ id, instruction: Between(pt1, pt2) })
	_ => Err(InvalidInstruction)
}

parse_instructions : Str -> Try(Instructions, _)
parse_instructions = |input| {
	input
		|>
		Str.trim
		|>
		Str.split_on("\n")
		|>
		List.fold_try(
			Dict.empty(),
			|instructions, line| {
				{ id, instruction } = parse_instruction(line)?
				instructions.update(
					id,
					|entry| match entry {
						Err(Missing) => Ok([instruction])
						Ok(existing) => Ok(existing.append(instruction))
					},
				)
					|> Ok
			},
		)
}

example : Str
example =
	\\A is at 10606,13707
	\\B is +17,-161 from A
	\\C is -91,+60 from D
	\\E is at 10379,13888
	\\G is +0,-0 from H
	\\SHOVEL is between F and C
	\\F is at 9960,13817
	\\D is between E and B

expect parse_instructions(example) == Ok(
	Dict.from_list([
		("A", [At((10606, 13707))]),
		("B", [From("A", { dx: 17, dy: -161 })]),
		("C", [From("D", { dx: -91, dy: 60 })]),
		("E", [At((10379, 13888))]),
		("G", [From("H", { dx: 0, dy: 0 })]),
		("SHOVEL", [Between("F", "C")]),
		("F", [At((9960, 13817))]),
		("D", [Between("E", "B")]),
	]),
)

part1 : Str -> Try(Point, _)
part1 = |_| {
	Ok((42, 42))
}

expect part1(example) == Ok((10185, 13797))

main! = |_| {
	echo!("Hi\n")
	Ok({})
}
