TREE = 1
GROUND = 0

Grid = list[list[int]]


def parse_grid(input: str) -> Grid:
    rows = input.strip().splitlines()
    return [[TREE if c == "#" else GROUND for c in row] for row in rows]


assert parse_grid("#..\n.##") == [[TREE, GROUND, GROUND], [GROUND, TREE, TREE]]


def corners_form_square(grid: Grid, point: tuple[int, int], delta: int) -> bool:
    x, y = point
    corner_coords = [(x, y), (x + delta, y), (x, y + delta), (x + delta, y + delta)]
    return all(grid[y][x] == TREE for (x, y) in corner_coords)


assert corners_form_square(
    parse_grid("""#...#
.##..
.##..
.....
#...#"""),
    (1, 1),
    1,
)


def part1(input: str) -> int:
    grid = parse_grid(input)
    n_rows = len(grid)
    n_cols = len(grid[0])
    count = 0
    for y in range(n_rows):
        for x in range(n_cols):
            delta_max = min(n_cols - y, n_rows - x)
            for delta in range(1, delta_max):
                count += corners_form_square(grid, (x, y), delta)
    return count


def corners_form_rotated_square(
    grid: Grid, point: tuple[int, int], dx: int, dy: int
) -> bool:
    x, y = point
    corner_coords = [
        (x, y),
        (x + dx, y + dy),
        (x + dx - dy, y + dy + dx),
        (x - dy, y + dx),
    ]
    return all(grid[y][x] == TREE for (x, y) in corner_coords)


assert corners_form_rotated_square(
    parse_grid(""".#...
....#
.....
#....
...#.
"""),
    (1, 0),
    3,
    1,
)


def part2(input: str) -> int:
    grid = parse_grid(input)
    n_rows = len(grid)
    n_cols = len(grid[0])
    count = 0
    for y in range(n_rows):
        for x in range(n_cols):
            for dx in range(1, n_cols - x + 1):
                for dy in range(0, n_rows - y + 1):
                    count += corners_form_rotated_square(grid, (x, y), dx, dy)
    return count


if __name__ == "__main__":
    with open("./data/day_3_input.txt", "r") as f:
        input = f.read()
    ans1 = part1(input)
    print(f"Answer for part 1 is {ans1}")
    ans2 = part2(input)
    print(f"Answer for part 2 is {ans2}")
