main! = |_| {
	echo!("Hi\n")
	Ok({})
}

part1 : Str -> Try(U64, _)
part1 = |_| {
	Ok(42)
}

expect part1("[9] [*9] [/2] [1->9] [oct] [bksp]") == Ok(4268)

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
	Append(n) => U64.from_str(val.to_str().with_prefix(n.to_str())) ?? crash "append should work"
	Mult(n) => val * n
	Div(n) => val / n
	Replace({ from, to }) => U64.from_str(val.to_str().replace_each(from.to_str(), to.to_str())) ?? crash "replace should work"
	Oct => U64.from_str(to_octal_str(val)) ?? crash "to octal should work"
	Bksp if val >= 10 => U64.from_str(Str.from_utf8_lossy(val.to_str().to_utf8().drop_last(1))) ?? crash "bksp should work"
	Bksp => 0
}

expect press_button(3, Append(3)) == 33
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
