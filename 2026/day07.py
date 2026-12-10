import z3
from aocd.models import Puzzle
from util import Vec2

puzzle = Puzzle(2026, int("07"))


def solve_a(input: str):
    m: dict[str, str] = {}
    for line in input.splitlines():
        a, where = line.split(" ", 1)
        m[a] = where

    def pc(s: str) -> Vec2[int]:
        x, y = s.split(",")
        return Vec2(int(x), int(y))

    def find(what: str) -> Vec2[int]:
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
    vars: dict[str, list[z3.ArithRef]] = {}

    def get_v(u: str):
        if u not in vars:
            vars[u] = z3.Reals(f"{u}_X {u}_Y")
        return vars[u]

    solver = z3.Solver()

    for line in input.splitlines():
        match line.split():
            case [u, "is", "at", coords]:
                ux, uy = get_v(u)
                ex, ey = map(int, coords.split(","))
                solver.add(ux == ex, uy == ey)  # pyright: ignore[reportUnknownMemberType]
            case [u, "is", coords, "from", reference]:
                ux, uy = get_v(u)
                dx, dy = map(int, coords.split(","))
                rx, ry = get_v(reference)
                solver.add(ux == rx + dx)  # pyright: ignore[reportUnknownMemberType]
                solver.add(uy == ry + dy)  # pyright: ignore[reportUnknownMemberType]
            case [u, "is", "between", v, "and", w]:
                ux, uy = get_v(u)
                vx, vy = get_v(v)
                wx, wy = get_v(w)
                solver.add(ux * 2 == vx + wx)  # pyright: ignore[reportUnknownMemberType]
                solver.add(uy * 2 == vy + wy)  # pyright: ignore[reportUnknownMemberType]
            case _:
                assert False

    assert solver.check() == z3.sat  # pyright: ignore[reportUnknownMemberType]
    model = solver.model()
    x, y = get_v("X")
    return f"{model[x]},{model[y]}"


puzzle.answer_a = solve_a(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
