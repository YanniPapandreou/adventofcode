import "input.txt" as problem_input : Str

main! = |_| {
	ans1 = part1(problem_input)?
	echo!("Answer for part 1 is ${ans1.to_str()}\n")
	ans2 = part2(problem_input)?
	echo!("Answer for part 2 is ${ans2.to_str()}\n")
	Ok({})
}

part1 : Str -> Try(U64, _)
part1 = |input| {
	get_barcodes(input).fold_try(
		0,
		|tot, barcode| match process_barcode(barcode) {
			Ok(n) => Ok(tot + n)
			Err(e) => Err(e)
		},
	)
}

expect part1(
	\\rgbrgbrgbr
	\\?rv
	\\o??v???y
	\\??bg?v??
	\\??b?????
	\\???
) == Ok(16)

Color : [R, O, Y, G, B, V]

Barcode : List(Try(Color, [Illegible]))

Candidate : List(Color)

parse_barcode_str : Str -> Barcode
parse_barcode_str = |barcode_str| {
	barcode_str.to_utf8().map(
		|c| match c {
			'r' => Ok(R)
			'o' => Ok(O)
			'y' => Ok(Y)
			'g' => Ok(G)
			'b' => Ok(B)
			'v' => Ok(V)
			'?' => Err(Illegible)
			_ => crash "invalid barcode str: ${barcode_str}"
		},
	)
}

expect parse_barcode_str("?rv") == [Err(Illegible), Ok(R), Ok(V)]

get_barcodes : Str -> List(Barcode)
get_barcodes = |input| {
	input
		|>
		Str.trim
		|> Str.split_on("\n")
		|> List.map(parse_barcode_str)
}

expect get_barcodes(
	\\rgbr
	\\?rv
) == [[Ok(R), Ok(G), Ok(B), Ok(R)], [Err(Illegible), Ok(R), Ok(V)]]

can_extend_pattern : Barcode, Candidate, U64 -> Bool
can_extend_pattern = |barcode, partial_pattern, pattern_len| {
	pattern_len_so_far = partial_pattern.len()
	barcode.fold_with_index_until(
		True,
		|_, entry, i| {
			pos_in_pattern = i % pattern_len
			if pos_in_pattern < pattern_len_so_far {
				match entry {
					Ok(tar) => {
						match partial_pattern.get_wrap(pos_in_pattern) {
							Ok(pat) if tar != pat => Break(False)
							_ => Continue(True)
						}
					}
					Err(_) => Continue(True)
				}
			} else {
				Continue(True)
			}
		},
	)
}

expect !can_extend_pattern(parse_barcode_str("?rv"), [R, V], 3)
expect can_extend_pattern(parse_barcode_str("o??v???y"), [O], 5)
expect !can_extend_pattern(parse_barcode_str("o??v???y"), [R, O], 5)

candidate_works : Barcode, Candidate -> Bool
candidate_works = |barcode, candidate| {
	if candidate.is_empty() {
		return False
	}
	barcode.fold_with_index_until(
		True,
		|_, entry, i| {
			match entry {
				Ok(tar) => {
					candidate_color = candidate.get_wrap(i) ?? crash "candidate shouldn't be empty here"
					if tar != candidate_color {
						Break(False)
					} else {
						Continue(True)
					}
				}
				Err(_) => Continue(True)
			}
		},
	)
}

expect !candidate_works(parse_barcode_str("?rv"), [R, V])
expect candidate_works(parse_barcode_str("?rv"), [V, R])

find_valid_pattern : Barcode, List(Color), U64, Candidate -> Bool
find_valid_pattern = |barcode, available_colors, pattern_len, pattern| {
	if pattern.len() == pattern_len {
		return candidate_works(barcode, pattern)
	}
	available_colors.fold_until(
		False,
		|_, color| {
			new_pattern = pattern.append(color)
			if can_extend_pattern(barcode, new_pattern, pattern_len) {
				if find_valid_pattern(barcode, available_colors, pattern_len, new_pattern) {
					Break(True)
				} else {
					Continue(False)
				}
			} else {
				Continue(False)
			}
		},
	)
}

process_barcode : Barcode -> Try(U64, _)
process_barcode = |barcode| {
	barcode_uni_colors = Set.from_list(barcode.keep_oks(|x| x)).to_list()
	n_uni_barcode_colors = barcode_uni_colors.len()
	if n_uni_barcode_colors == 0 {
		return Ok(1)
	}
	barcode_len = barcode.len()
	for n in n_uni_barcode_colors..=barcode_len {
		if find_valid_pattern(barcode, barcode_uni_colors, n, []) {
			return Ok(n)
		}
	}
	Err(ReachedEnd)
}

expect process_barcode(parse_barcode_str("rgbrgbrgb")) == Ok(3)
expect process_barcode(parse_barcode_str("?rv")) == Ok(2)
expect process_barcode(parse_barcode_str("o??v???y")) == Ok(5)

part2 : Str -> Try(U64, _)
part2 = |input| {
	input |> Str.trim |> Str.replace_each("\n", "") |> parse_barcode_str |> process_barcode
}

expect part2(
	\\rro??
	\\?g
	\\?g???
	\\??r?????
	\\??g?
	\\??
	\\yy?v?o
	\\???v
	\\b?g??
	\\?y??v?or
	\\????r?o
	\\??
	\\?????
	\\?r??v?r
) == Ok(16)
