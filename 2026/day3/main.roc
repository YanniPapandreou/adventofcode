import "input.txt" as problem_input : Str

main! = |_| {
	ans1 = part1(problem_input)?
	echo!("Answer to part 1 is: ${ans1.to_str()}\n")
	ans2 = part2(problem_input)?
	echo!("Answer to part 2 is: ${ans2.to_str()}\n")
	Ok({})
}

part1 : Str -> Try(U64, _)
part1 = |input| {
	grid = parse_grid(input)?
	n_rows = grid.len()
	n_cols = grid.first()?.len()
	var $count = 0.U64
	for x in 0..<n_rows {
		for y in 0..<n_cols {
			delta_max = List.min([n_cols - x, n_rows - y])?
			for delta in 1..<delta_max {
				match corners_form_square(grid, (x, y), delta) {
					Ok(True) => {
						$count = $count + 1
					}
					Ok(False) => {}
					_ => crash "unexpected error: (x, y) = (${x.to_str()}, ${y.to_str()}), delta = ${delta.to_str()}"

				}
			}
		}
	}
	Ok($count)
}

expect part1(
	\\#...#
	\\.....
	\\.....
	\\.....
	\\#...#
) == Ok(1)

expect part1(
	\\.#..#
	\\.....
	\\.....
	\\.#..#
	\\.....
) == Ok(1)

expect part1(
	\\.....
	\\.....
	\\.##..
	\\.##..
	\\.....
) == Ok(1)

expect part1(
	\\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#
) == Ok(1)

expect part1(
	\\#..#
	\\.##.
	\\.##.
	\\#..#
) == Ok(2)

expect part1(
	\\#...#
	\\.....
	\\..#.#
	\\.....
	\\#.#.#
) == Ok(2)

expect part1(
	\\#...#..
	\\.......
	\\..#...#
	\\.......
	\\#...#..
	\\.......
	\\..#...#
) == Ok(2)

expect part1(
	\\.##..
	\\.##.#
	\\.....
	\\#.##.
	\\..##.
) == Ok(2)

expect part1(
	\\#.#.#
	\\.....
	\\#.#.#
	\\.....
	\\#.#.#
) == Ok(5)

expect part1(
	\\#####
	\\#####
	\\#####
	\\#####
	\\#####
) == Ok(30)

Cell : [Tree, Ground]

Row : List(Cell)

Grid : List(Row)

parse_grid : Str -> Try(Grid, _)
parse_grid = |input| {
	input
		|>
		Str.trim
		|>
		Str.split_on("\n")
		|>
		List.map_try(
			|line| line.to_utf8().map_try(
				|c| match c {
					'.' => Ok(Ground)
					'#' => Ok(Tree)
					_ => Err(InvalidCellChar)
				},
			),
		)
}

expect parse_grid(
	\\#..
	\\.##
) == Ok([[Tree, Ground, Ground], [Ground, Tree, Tree]])
expect parse_grid(
	\\# .
	\\.##
) == Err(InvalidCellChar)

corners_form_square : Grid, (U64, U64), U64 -> Try(Bool, _)
corners_form_square = |grid, (x, y), delta| {
	corner_coords = [(x, y), (x + delta, y), (x, y + delta), (x + delta, y + delta)]
	corners = corner_coords.map_try(|(i, j)| get_cell(grid, i, j))?
	Ok(corners.all(|cell| cell == Tree))
}

get_cell : Grid, U64, U64 -> Try(Cell, _)
get_cell = |grid, i, j| {
	match grid.get(i) {
		Ok(row) => row.get(j)
		Err(e) => Err(e)
	}
}

expect corners_form_square(
	parse_grid(
		\\#...#
		\\.....
		\\.....
		\\.....
		\\#...#
	)?,
	(0, 0),
	4,
) == Ok(True)

expect corners_form_square(
	parse_grid(
		\\#...#
		\\.##..
		\\.##..
		\\.....
		\\#...#
	)?,
	(1, 1),
	1,
) == Ok(True)

expect corners_form_square(
	parse_grid(
		\\#...#
		\\.##..
		\\.#...
		\\.....
		\\#...#
	)?,
	(1, 1),
	1,
) == Ok(False)

expect corners_form_square(
	parse_grid(
		\\#...#
		\\.##..
		\\.#...
		\\.....
		\\#...#
	)?,
	(1, 1),
	1,
) == Ok(False)

combinations : List(a), U64 -> List(List(a))
combinations = |items, r| {
	if r == 0 {
		[[]]
	} else {
		match items {
			[] => []
			[first, .. as rest] => {
				with_first = combinations(rest, r - 1).map(|combination| combination.prepend(first))
				without_first = combinations(rest, r)
				List.concat(with_first, without_first)
			}
		}
	}
}

find_tree_inds : Grid -> List((U64, U64))
find_tree_inds = |grid| {
	if grid.is_empty() {
		return []
	}
	grid.fold_with_index(
		[],
		|inds, row, row_ind| {
			inds.concat(
				row.fold_with_index(
					[],
					|row_inds, cell, col_ind| match cell {
						Tree => row_inds.append((row_ind, col_ind))
						Ground => row_inds
					},
				),
			)
		},
	)
}

expect find_tree_inds(
	parse_grid(
		\\.#..#
		\\.....
		\\.....
		\\.#..#
		\\.....
	)?,
) == [(0, 1), (0, 4), (3, 1), (3, 4)]

distSq : (U64, U64), (U64, U64) -> U64
distSq = |(x1, y1), (x2, y2)| {
	dx = if x1 < x2 {
		x2 - x1
	} else {
		x1 - x2
	}
	dy = if y1 < y2 {
		y2 - y1
	} else {
		y1 - y2
	}
	dx * dx + dy * dy
}

is_rotated_square : List((U64, U64)) -> Bool
is_rotated_square = |corners| {
	if corners.len() != 4 {
		return False
	}
	dists = combinations(corners, 2).map(
		|combos| {
			match combos {
				[pt1, pt2] => distSq(pt1, pt2)
				_ => crash "impossible"
			}
		},
	).sort()
	sides_equal = Set.from_list(dists.take_first(4)).len() == 1
	diags_equal = Set.from_list(dists.take_last(2)).len() == 1
	sides_equal and diags_equal
}

part2 : Str -> Try(U64, _)
part2 = |input| {
	grid = parse_grid(input)?
	n_rows = grid.len()
	n_cols = grid.first()?.len()
	var $count = 0.U64
	for x in 0..<n_cols {
		for y in 0..<n_rows {
			for dx in 1..=(n_cols - x) {
				for dy in 0..=(n_rows - y) {
					match corners_form_rotated_square(grid, (x, y), dx, dy) {
						Ok(True) => {
							$count = $count + 1
						}
						Ok(False) => {}
						_ => {
							dbg { x: x, y: y, dx: dx, dy: dy }
							crash "unexpected error: (x, y) = (${x.to_str()}, ${y.to_str()}), dx = ${dx.to_str()}, dy = ${dy.to_str()}"
						}
					}
				}
			}
		}
	}
	Ok($count)
}

expect part2(
	\\..#....
	\\....#..
	\\.#....#
	\\...#...
	\\#....#.
	\\..#....
	\\....#..
) == Ok(6)

corners_form_rotated_square : Grid, (U64, U64), U64, U64 -> Try(Bool, _)
corners_form_rotated_square = |grid, (x, y), dx, dy| {
	second = (x + dx, y + dy)
	third_x = match second.0.minus_try(dy) {
		Ok(new_x) => new_x
		Err(Overflow) => {
			return Ok(False)
		}
	}
	third_y = second.1 + dx
	third = (third_x, third_y)
	fourth_x = match x.minus_try(dy) {
		Ok(new_x) => new_x
		Err(Overflow) => {
			return Ok(False)
		}
	}
	fourth = (fourth_x, y + dx)
	corner_coords = [(x, y), second, third, fourth]
	corners = match corner_coords.map_try(|(i, j)| get_cell(grid, j, i)) {
		Ok(vals) => vals
		Err(_) => return Ok(False)
	}
	Ok(corners.all(|cell| cell == Tree))
}

expect corners_form_rotated_square(
	parse_grid(
		\\.#...
		\\....#
		\\.....
		\\#....
		\\...#.
	)?,
	(1, 0),
	3,
	1,
) == Ok(True)
