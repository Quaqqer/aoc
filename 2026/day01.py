#  1   00:02:59   00:03:17
# a little slow to start thinking today, but it went somewhat okay! :)

from collections import Counter

from aocd.models import Puzzle
from util import ints

puzzle = Puzzle(2026, int("01"))


def solve_a():
    ns = ints(puzzle.input_data.splitlines())
    [x, y, z, *_] = sorted(((k, v) for v, k in Counter(ns).items()), reverse=True)
    return x[1] * y[1] * z[1]


def solve_b():
    ns = ints(puzzle.input_data.splitlines())
    [x, y, z, *_] = sorted((k, v) for v, k in Counter(ns).items())
    return x[1] * y[1] * z[1]


puzzle.answer_a = solve_a()
puzzle.answer_b = solve_b()
