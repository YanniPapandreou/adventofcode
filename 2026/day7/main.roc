import "input.txt" as problem_input : Str

PointId : Str

Point : (I64, I64)

Delta : { dx : I64, dy : I64 }

Instruction : [At(Point), From(PointId, Delta), Between(PointId, PointId)]

Instructions : Dict(PointId, List(Instruction))

PointLocs : Dict(PointId, Point)

PointsInfo : { locs : PointLocs, instructions : Instructions }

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

resolve_at_instructions : PointsInfo -> PointsInfo
resolve_at_instructions = |{ locs: init_locs, instructions: init_instructions }| {
	new_locs = init_instructions.fold(
		init_locs,
		|locs, id, instructions_list| {
			instructions_list.fold(
				locs,
				|state, ins| match ins {
					At(pt) => state.insert(id, pt)
					_ => state
				},
			)
		},
	)
	new_instructions = init_instructions.map(
		|_id, instructions_list| {
			instructions_list.keep_if(
				|ins| match ins {
					At(_) => False
					_ => True
				},
			)
		},
	)
	{ locs: new_locs, instructions: new_instructions }
}

expect resolve_at_instructions({
	locs: Dict.empty(),
	instructions: Dict.from_list([
		("A", [At((1, 2))]),
		("B", [From("A", { dx: 1, dy: 2 })]),
	]),
}) == {
	locs: Dict.from_list([("A", (1, 2))]),
	instructions: Dict.from_list([
		("A", []),
		("B", [From("A", { dx: 1, dy: 2 })]),
	]),
}

resolve_from_instructions : PointsInfo -> PointsInfo
resolve_from_instructions = |{ locs: init_locs, instructions: init_instructions }| {
	new_locs = init_instructions.fold(
		init_locs,
		|locs, id, instructions_list| {
			instructions_list.fold(
				locs,
				|state, ins| match ins {
					From(pt, { dx, dy }) if locs.get(pt).is_ok() => {
						pt_loc = locs.get(pt) ?? crash "unreachable"
						state.insert(id, (pt_loc.0 + dx, pt_loc.1 + dy))
					}
					_ => state
				},
			)
		},
	)
	new_instructions = init_instructions.map(
		|_id, instructions_list| {
			instructions_list.keep_if(
				|ins| match ins {
					From(pt, _) if init_locs.get(pt).is_ok() => False
					_ => True
				},
			)
		},
	)
	{ locs: new_locs, instructions: new_instructions }
}

expect resolve_from_instructions({
	locs: Dict.from_list([("A", (1, 2))]),
	instructions: Dict.from_list([
		("A", []),
		("B", [From("A", { dx: 1, dy: 2 })]),
	]),
}) == {
	locs: Dict.from_list([("A", (1, 2)), ("B", (2, 4))]),
	instructions: Dict.from_list([
		("A", []),
		("B", []),
	]),
}

resolve_between_instructions : PointsInfo -> PointsInfo
resolve_between_instructions = |{ locs: init_locs, instructions: init_instructions }| {
	new_locs = init_instructions.fold(
		init_locs,
		|locs, id, instructions_list| {
			instructions_list.fold(
				locs,
				|state, ins| match ins {
					Between(pt1, pt2) if locs.get(pt1).is_ok() and locs.get(pt2).is_ok() => {
						pt1_loc = locs.get(pt1) ?? crash "unreachable"
						pt2_loc = locs.get(pt2) ?? crash "unreachable"
						state.insert(id, ((pt1_loc.0 + pt2_loc.0) / 2, (pt1_loc.1 + pt2_loc.1) / 2))
					}
					_ => state
				},
			)
		},
	)
	new_instructions = init_instructions.map(
		|_id, instructions_list| {
			instructions_list.keep_if(
				|ins| match ins {
					Between(pt1, pt2) if init_locs.get(pt1).is_ok() and init_locs.get(pt2).is_ok() => False
					_ => True
				},
			)
		},
	)
	{ locs: new_locs, instructions: new_instructions }
}

expect resolve_between_instructions({
	locs: Dict.from_list([("A", (1, 2)), ("B", (3, 4))]),
	instructions: Dict.from_list([("A", []), ("B", []), ("C", [Between("A", "B")])]),
}) == {
	locs: Dict.from_list([("A", (1, 2)), ("B", (3, 4)), ("C", (2, 3))]),
	instructions: Dict.from_list([("A", []), ("B", []), ("C", [])]),
}

resolve_from_instructions_inverse : PointsInfo -> PointsInfo
resolve_from_instructions_inverse = |{ locs: init_locs, instructions: init_instructions }| {
	new_locs = init_instructions.fold(
		init_locs,
		|locs, id, instructions_list| {
			instructions_list.fold(
				locs,
				|state, ins| match ins {
					From(pt, { dx, dy }) if locs.get(id).is_ok() and locs.get(pt).is_err() => {
						id_loc = locs.get(id) ?? crash "unreachable"
						state.insert(pt, (id_loc.0 - dx, id_loc.1 - dy))
					}
					_ => state
				},
			)
		},
	)
	new_instructions = init_instructions.map(
		|id, instructions_list| {
			instructions_list.keep_if(
				|ins| match ins {
					From(pt, _) if init_locs.get(id).is_ok() and init_locs.get(pt).is_err() => False
					_ => True
				},
			)
		},
	)
	{ locs: new_locs, instructions: new_instructions }
}

expect resolve_from_instructions_inverse({
	locs: Dict.from_list([("B", (2, 4))]),
	instructions: Dict.from_list([
		("A", []),
		("B", [From("A", { dx: 1, dy: 2 })]),
	]),
}) == {
	locs: Dict.from_list([("A", (1, 2)), ("B", (2, 4))]),
	instructions: Dict.from_list([
		("A", []),
		("B", []),
	]),
}

resolve_between_instructions_inverse : PointsInfo -> PointsInfo
resolve_between_instructions_inverse = |{ locs: init_locs, instructions: init_instructions }| {
	new_locs = init_instructions.fold(
		init_locs,
		|locs, id, instructions_list| {
			instructions_list.fold(
				locs,
				|state, ins| match ins {
					Between(pt1, pt2) if locs.get(id).is_ok() and locs.get(pt1).is_err() and locs.get(pt2).is_ok() => {
						id_loc = locs.get(id) ?? crash "unreachable"
						pt2_loc = locs.get(pt2) ?? crash "unreachable"
						state.insert(pt1, (2 * id_loc.0 - pt2_loc.0, 2 * id_loc.1 - pt2_loc.1))
					}
					Between(pt1, pt2) if locs.get(id).is_ok() and locs.get(pt1).is_ok() and locs.get(pt2).is_err() => {
						id_loc = locs.get(id) ?? crash "unreachable"
						pt1_loc = locs.get(pt1) ?? crash "unreachable"
						state.insert(pt2, (2 * id_loc.0 - pt1_loc.0, 2 * id_loc.1 - pt1_loc.1))
					}
					_ => state
				},
			)
		},
	)
	new_instructions = init_instructions.map(
		|id, instructions_list| {
			instructions_list.keep_if(
				|ins| match ins {
					Between(pt1, pt2) if init_locs.get(id).is_ok() and init_locs.get(pt1).is_err() and init_locs.get(pt2).is_ok() => False
					Between(pt1, pt2) if init_locs.get(id).is_ok() and init_locs.get(pt1).is_ok() and init_locs.get(pt2).is_err() => False
					_ => True
				},
			)
		},
	)
	{ locs: new_locs, instructions: new_instructions }
}

expect resolve_between_instructions_inverse({
	locs: Dict.from_list([("A", (1, 2)), ("C", (2, 3))]),
	instructions: Dict.from_list([("A", []), ("B", []), ("C", [Between("A", "B")])]),
}) == {
	locs: Dict.from_list([("A", (1, 2)), ("B", (3, 4)), ("C", (2, 3))]),
	instructions: Dict.from_list([("A", []), ("B", []), ("C", [])]),
}

expect resolve_between_instructions_inverse({
	locs: Dict.from_list([("B", (3, 4)), ("C", (2, 3))]),
	instructions: Dict.from_list([("A", []), ("B", []), ("C", [Between("A", "B")])]),
}) == {
	locs: Dict.from_list([("A", (1, 2)), ("B", (3, 4)), ("C", (2, 3))]),
	instructions: Dict.from_list([("A", []), ("B", []), ("C", [])]),
}

resolve_until_found : PointsInfo, PointId -> Try(Point, _)
resolve_until_found = |state, target| {
	# Try to get the target from current locs
	match state.locs.get(target) {
		Ok(point) => Ok(point)
		Err(KeyNotFound) => {
			# Apply one round of From and Between resolutions
			new_state = state
				|> resolve_from_instructions
				|> resolve_between_instructions
				|> resolve_from_instructions_inverse
				|> resolve_between_instructions_inverse
			# Check if we made progress (locs grew)
			if state.locs.len() == new_state.locs.len() {
				Err(CannotResolve)
			} else {
				resolve_until_found(new_state, target)
			}
		}
	}
}

part1 : Str -> Try(Point, _)
part1 = |input| {
	instructions = parse_instructions(input)?
	initial_state = {
		locs: Dict.empty(),
		instructions: instructions,
	}
	# Resolve At instructions once upfront
	state = initial_state |> resolve_at_instructions
	# Then loop for From/Between
	resolve_until_found(state, "SHOVEL")
}

part2 : Str -> Try(Point, _)
part2 = |input| {
	instructions = parse_instructions(input)?
	initial_state = {
		locs: Dict.empty(),
		instructions: instructions,
	}
	# Resolve At instructions once upfront
	state = initial_state |> resolve_at_instructions
	# Then loop for From/Between
	resolve_until_found(state, "X")
}

expect part1(example) == Ok((10185, 13797))
expect part2(
	\\A is at 0,0
	\\A is between SHOVEL and X
	\\SHOVEL is 10,10 from X
) == Ok((-5, -5))

main! = |_| {
	ans1 = part1(problem_input)?
	echo!("Answer for part1 is ${ans1.0.to_str()},${ans1.1.to_str()}\n")
	ans2 = part2(problem_input)?
	echo!("Answer for part2 is ${ans2.0.to_str()},${ans2.1.to_str()}\n")
	Ok({})
}
