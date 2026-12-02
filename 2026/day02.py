# 2   00:08:35   00:14:05
# Took some time to understand what todays puzzle was about, what was the
# actual input data and what was the order.

from collections import Counter

from aocd.models import Puzzle

puzzle = Puzzle(2026, int("02"))

ORDER = "roygbv"


def solve_a(input: str):
    pos = 0
    for goal in input:
        i = pos % len(ORDER)
        travel = (ORDER.find(goal) - i - 1) % len(ORDER) + 1
        pos += travel
    return pos


def solve_b(input: str):
    pos = 0
    count = Counter(input)
    for goal in "rvbgyo":
        for _ in range(count[goal]):
            i = pos % 6
            travel = (ORDER.find(goal) - i - 1) % len(ORDER) + 1
            pos += travel
    return pos


puzzle.answer_a = solve_a(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
