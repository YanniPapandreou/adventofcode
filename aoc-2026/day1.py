from math import prod
from collections import Counter

example = """
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
"""


def parse_input(input: str) -> list[int]:
    return [int(n) for n in input.strip().split("\n")]


def part1(input: str) -> int:
    nums = parse_input(input)
    counts = Counter(nums)
    top_three = counts.most_common(3)
    return prod([n for (n, _) in top_three])


assert part1(example) == 186276


def part2(input: str) -> int:
    nums = parse_input(input)
    counts = Counter(nums)
    bottom_three = sorted(counts.items(), key=lambda p: p[1])[:3]
    return prod([n for (n, _) in bottom_three])


assert part2(example) == 193050

if __name__ == "__main__":
    with open("./data/day_1_input.txt", "r") as f:
        input = f.read()
    ans1 = part1(input)
    print(f"Answer to part 1 is {ans1}")
    ans2 = part2(input)
    print(f"Answer to part 2 is {ans2}")
