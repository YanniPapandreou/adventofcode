import "input.txt" as problem_input : Str

main! = |_| {
	ans1 = part1(problem_input)?
	echo!("Answer to part 1 is ${ans1.to_str()}\n")
	ans2 = part2(problem_input)?
	echo!("Answer to part 2 is ${ans2.to_str()}\n")
	Ok({})
}

part1 : Str -> Try(U64, _)
part1 = |input| {
	buttons = parse_input(input)?
	seen_vals = (0..=3)
		.iter()
		.fold(
			Set.empty(),
			|seen, r| {
				samples(buttons, r).fold(
					seen,
					|s, sample| {
						s.insert(evaluate_buttons(sample))
					},
				)
			},
		).to_list()
	Ok(seen_vals.sum())
}

expect part1("[9] [*9] [/2] [1->9] [oct] [bksp]") == Ok(4268)

part2 : Str -> Try(U64, _)
part2 = |input| {
	buttons = parse_input(input)?
	seen_vals = reachable_values(buttons).to_list()
	Ok(seen_vals.sum())
}

expect part2("[9] [*9] [/2] [1->9] [oct] [bksp]") == Ok(35332647)

Button : [Append(U64), Mult(U64), Div(U64), Replace({ from : U64, to : U64 }), Oct, Bksp]

parse_button : Str -> Try(Button, _)
parse_button = |button_str| {
	if !button_str.starts_with("[") or !button_str.ends_with("]") {
		return Err(InvalidButtonStr)
	}
	payload = button_str.replace_each("[", "").replace_each("]", "")
	if payload == "oct" {
		return Ok(Oct)
	}
	if payload == "bksp" {
		return Ok(Bksp)
	}
	if payload.starts_with("*") {
		num = U64.from_str(payload.replace_each("*", ""))?
		return Ok(Mult(num))
	}
	if payload.starts_with("/") {
		num = U64.from_str(payload.replace_each("/", ""))?
		return Ok(Div(num))
	}
	if payload.contains("->") {
		nums = payload.split_on("->").map_try(|s| U64.from_str(s))?
		if nums.len() != 2 {
			return Err(InvalidButtonStr)
		}
		return Ok(Replace({ from: nums.first()?, to: nums.last()? }))
	}
	num = U64.from_str(payload)?
	Ok(Append(num))
}

expect parse_button("[9]") == Ok(Append(9))
expect parse_button("[*9]") == Ok(Mult(9))
expect parse_button("[1->9]") == Ok(Replace({ from: 1, to: 9 }))
expect parse_button("[oct]") == Ok(Oct)
expect parse_button("[bksp]") == Ok(Bksp)

parse_input : Str -> Try(List(Button), _)
parse_input = |input| {
	input |> Str.trim |> Str.split_on(" ") |> List.map_try(parse_button)
}

expect parse_input("[9] [*9] [/2] [1->9] [oct] [bksp]") == Ok([Append(9), Mult(9), Div(2), Replace({ from: 1, to: 9 }), Oct, Bksp])

press_button : U64, Button -> U64
press_button = |val, button| match button {
	Append(n) if val == 0 => n
	Append(n) => U64.from_str(val.to_str().concat(n.to_str())) ?? crash "append should work"
	Mult(n) => val * n
	Div(n) => val / n
	Replace({ from, to }) => U64.from_str(val.to_str().replace_each(from.to_str(), to.to_str())) ?? crash "replace should work"
	Oct => U64.from_str(to_octal_str(val)) ?? crash "to octal should work"
	Bksp if val >= 10 => U64.from_str(Str.from_utf8_lossy(val.to_str().to_utf8().drop_last(1))) ?? crash "bksp should work"
	Bksp => 0
}

expect press_button(0, Append(3)) == 3
expect press_button(3, Append(3)) == 33
expect press_button(11, Append(9)) == 119
expect press_button(123, Mult(11)) == 1353
expect press_button(118, Div(7)) == 16
expect press_button(101, Replace({ from: 1, to: 8 })) == 808
expect press_button(0, Replace({ from: 0, to: 8 })) == 8
expect press_button(123, Oct) == 173
expect press_button(26, Bksp) == 2
expect press_button(2, Bksp) == 0

to_octal_str : U64 -> Str
to_octal_str = |n|
	if n < 8 {
		n.to_str()
	} else {
		"${to_octal_str(n / 8)}${to_octal_str(n % 8)}"
	}

expect to_octal_str(123) == "173"

evaluate_buttons : List(Button) -> U64
evaluate_buttons = |buttons| buttons.fold(0, press_button)

expect evaluate_buttons(parse_input("[9] [oct] [bksp]")?) == 1
expect evaluate_buttons(parse_input("[9] [oct] [9]")?) == 119
expect evaluate_buttons([]) == 0

# Build the sample corresponding to an integer interpeted in base n
sample_at : List(a), U64, U64, U64 -> List(a)
sample_at = |items, n, r, index| {
	(0..<r)
		.iter()
		.map(
			|position| {
				exponent = r - position - 1
				divisor = n.pow(exponent)
				digit = (index / divisor) % n

				items.get(digit) ?? crash "Invalid sample index"
			},
		)
		.collect()
}

# Return all length-r samples, with replacement
samples : List(a), U64 -> Iter(List(a))
samples = |items, r| {
	n = items.len()

	total = if r == 0 {
		1
	} else if n == 0 {
		0
	} else {
		n.pow_try(r) ?? crash "n^r overflowed"
	}

	Iter.custom(
		{
			items,
			r,
			n,
			index: 0,
			count: total,
		},
		Ok(total),
		|state| {
			if state.index >= state.count {
				Err(NoMore)
			} else {
				sample = sample_at(
					state.items,
					state.n,
					state.r,
					state.index,
				)

				next_state = {
					items: state.items,
					r: state.r,
					n: state.n,
					index: state.index + 1,
					count: state.count,
				}

				Ok((sample, next_state))
			}
		},
	)
}

expect List.from_iter(samples(["a", "b", "c"], 2)) == [["a", "a"], ["a", "b"], ["a", "c"], ["b", "a"], ["b", "b"], ["b", "c"], ["c", "a"], ["c", "b"], ["c", "c"]]

safely_press_button : U64, Button -> U64
safely_press_button = |val, button| {
	new_val = press_button(val, button)
	if new_val > 9999 {
		val
	} else {
		new_val
	}
}

expect safely_press_button(4096, Mult(2)) == 8192
expect safely_press_button(8192, Mult(2)) == 8192
expect safely_press_button(101, Mult(2)) == 202

reachable_values : List(Button) -> Set(U64)
reachable_values = |buttons| {
	visit_values(buttons, Set.from_list([0]), [0])
}

visit_values : List(Button), Set(U64), List(U64) -> Set(U64)
visit_values = |buttons, seen, pending| match pending {
	[] => seen
	[value, .. as rest] => {
		{ seen: next_seen, pending: next_pending } = buttons.fold(
			{ seen, pending: rest },
			|state, button| {
				next_value = safely_press_button(value, button)

				if state.seen.contains(next_value) {
					state
				} else {
					{
						seen: state.seen.insert(next_value),
						pending: state.pending.append(next_value),
					}
				}
			},
		)
		visit_values(buttons, next_seen, next_pending)
	}
}
