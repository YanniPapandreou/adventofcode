STR_TO_VALS = {"o": 0, "y": 1, "g": 2, "b": 3, "v": 4, "r": 5}


def parse_input(input: str) -> list[int]:
    return [STR_TO_VALS[c] for c in input.strip()]


def total_distance(program: list[int]) -> int:
    pos = 0
    current = 5
    for target in program:
        pos = pos + (5 + target - current) % 6 + 1
        current = target
    return pos


def part1(input: str) -> int:
    program = parse_input(input)
    return total_distance(program)


assert part1("roygbv") == 11
assert part1("vbgyor") == 30
assert part1("vvvvvv") == 35


def part2(input: str) -> int:
    program = parse_input(input)
    program.sort(reverse=True)
    return total_distance(program)


if __name__ == "__main__":
    with open("./data/day_2_input.txt", "r") as f:
        input = f.read()
    ans1 = part1(input)
    print(f"Answer to part 1 is: {ans1}")
    ans2 = part2(input)
    print(f"Answer to part 2 is: {ans2}")
