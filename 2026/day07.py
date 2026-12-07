import functools
import itertools
import math
import re
from collections import Counter, defaultdict, deque
from copy import copy, deepcopy
from dataclasses import dataclass

import util
import z3
from aocd.models import Puzzle
from util import Vec2, Vec3, cpp, ints, print_set_grid

puzzle = Puzzle(2026, int("07"))


def solve_a(input: str):
    m = {}
    for line in input.splitlines():
        a, where = line.split(" ", 1)
        m[a] = where

    def pc(s: str) -> Vec2:
        x, y = s.split(",")
        return Vec2(int(x), int(y))

    def find(what: str) -> Vec2:
        instructions = m[what]

        match instructions.split():
            case ["is", "at", coords]:
                return pc(coords)
            case ["is", coords, "from", reference]:
                return pc(coords) + find(reference)
            case ["is", "between", x, "and", y]:
                return (find(x) + find(y)) // Vec2(2, 2)
            case rest:
                assert False, f"Unexpected {rest}"

    x, y = find("SHOVEL").tup
    return f"{x},{y}"


def solve_b(input: str):
    vars = {}

    def get_v(u: str):
        if u not in vars:
            vars[u] = z3.Reals(f"{u}_X {u}_Y")
        return vars[u]

    solver = z3.Solver()
    solver.add()

    for line in input.splitlines():
        match line.split():
            case [u, "is", "at", coords]:
                ux, uy = get_v(u)
                ex, ey = map(int, coords.split(","))
                solver.add(ux == ex, uy == ey)
            case [u, "is", coords, "from", reference]:
                ux, uy = get_v(u)
                dx, dy = map(int, coords.split(","))
                rx, ry = get_v(reference)
                solver.add(ux == rx + dx)
                solver.add(uy == ry + dy)
            case [u, "is", "between", v, "and", w]:
                ux, uy = get_v(u)
                vx, vy = get_v(v)
                wx, wy = get_v(w)
                solver.add(ux * 2 == vx + wx)
                solver.add(uy * 2 == vy + wy)

    assert solver.check() == z3.sat
    model = solver.model()
    x, y = get_v("X")
    return f"{model[x]},{model[y]}"


puzzle.answer_a = solve_a(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
