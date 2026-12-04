# 3   00:11:26   00:17:50
# overslept by a few minutes, but today was pretty fun!
from aocd.models import Puzzle
from util import Grid, Vec2

puzzle = Puzzle(2026, int("03"))


def solve_a(input: str):
    g = Grid.from_lines(input)

    s = 0
    for col in range(g.cols):
        for row in range(g.rows):
            if g.get((col, row)) != "#":
                continue

            for w in range(1, min(g.cols, g.rows)):
                if (
                    g.get((col, row)) == "#"
                    and g.get((col + w, row)) == "#"
                    and g.get((col, row + w)) == "#"
                    and g.get((col + w, row + w)) == "#"
                ):
                    s += 1
    return s


def solve_b(input: str):
    g = Grid.from_lines(input)

    s = 0
    for col in range(g.cols):
        for row in range(g.rows):
            a = Vec2(col, row)

            if g.get(a.tup) != "#":
                continue

            for dx in range(1, g.cols - col):
                for dy in range(g.rows - row):
                    delta = Vec2(dx, dy)

                    b = a + delta
                    c = b + delta.rot_r()
                    d = c + delta.rot_r().rot_r()

                    if (
                        g.get(a.tup) == "#"
                        and g.get(b.tup) == "#"
                        and g.get(c.tup) == "#"
                        and g.get(d.tup) == "#"
                    ):
                        s += 1
    return s


puzzle.answer_a = solve_a(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
