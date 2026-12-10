from aocd.models import Puzzle
from util import ints

puzzle = Puzzle(2026, int("08"))


def sum_steps(n: int) -> int:
    return (n * (n + 1)) // 2


def find_step(seed_offset: int):
    lo = 0
    hi = 100000000000000

    while lo + 1 < hi:
        mi = (hi + lo) // 2

        if sum_steps(mi) <= seed_offset:
            lo = mi
        else:
            hi = mi

    return hi


def solve(input: str, add_start: int = 0):
    lines = input.splitlines()

    seed = lines[0].split(": ")[1]
    (pass_start,) = ints(lines[1])
    (pass_len,) = ints(lines[2])
    pass_start += add_start - 1  # Remove 1 offset

    def find_letter(i: int) -> str:
        if i < len(seed):
            return seed[i]

        seed_offset = i - len(seed)
        step = find_step(seed_offset)
        step_offset = seed_offset - sum_steps(step - 1)

        return find_letter(step * 2 - 1 - step_offset - 1)

    return "".join(find_letter(i) for i in range(pass_start, pass_start + pass_len))


puzzle.answer_a = solve(puzzle.input_data)
puzzle.answer_b = solve(puzzle.input_data, 100000000000000)
