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
				match corners_form_square(grid, (x.to_i64_try()?, y.to_i64_try()?), delta.to_i64_try()?) {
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

corners_form_square : Grid, (I64, I64), I64 -> Try(Bool, _)
corners_form_square = |grid, (x, y), delta| {
	corner_coords = [(x, y), (x + delta, y), (x, y + delta), (x + delta, y + delta)]
	corners = corner_coords.map_try(|(i, j)| get_cell(grid, i, j))?
	Ok(corners.all(|cell| cell == Tree))
}

get_cell : Grid, I64, I64 -> Try(Cell, _)
get_cell = |grid, i, j| {
	if i < 0 or j < 0 {
		return Err(OutOfBounds)
	}
	match grid.get(i.to_u64_try()?) {
		Ok(row) => row.get(j.to_u64_try()?)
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
					match corners_form_rotated_square(grid, (x.to_i64_try()?, y.to_i64_try()?), dx.to_i64_try()?, dy.to_i64_try()?) {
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

corners_form_rotated_square : Grid, (I64, I64), I64, I64 -> Try(Bool, _)
corners_form_rotated_square = |grid, (x, y), dx, dy| {
	corner_coords = [(x, y), (x + dx, y + dy), (x + dx - dy, y + dy + dx), (x - dy, y + dx)]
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
