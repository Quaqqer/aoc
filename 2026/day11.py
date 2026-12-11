from __future__ import annotations

from typing import override

from aocd.models import Puzzle


class Interval:
    def __init__(self, a: int, b: int):
        self.a: int = a
        self.b: int = b

    def intersection(self, other: Interval) -> Interval | None:
        a = max(self.a, other.a)
        b = min(self.b, other.b)
        if a < b:
            return Interval(a, b)

    def add(self, other: int) -> Interval:
        return Interval(self.a + other, self.b + other)

    def sub(self, other: int) -> Interval:
        return Interval(self.a - other, self.b - other)

    def inv(self) -> Interval:
        return Interval(-self.b + 1, -self.a + 1)

    def join(self, other: Interval) -> Interval | None:
        a, b = min(self, other), max(self, other)
        if b.a <= a.b:
            return Interval(a.a, b.b)

    def split(self, at: int) -> tuple[Interval | None, Interval | None]:
        """Return [a, at), [at, b)"""
        if at <= self.a:
            return None, self
        elif self.b <= at:
            return self, None
        return Interval(self.a, at), Interval(at, self.b)

    def len(self) -> int:
        return self.b - self.a

    @override
    def __eq__(self, other: object, /) -> bool:
        return isinstance(other, Interval) and self.a == other.a and self.b == other.b

    @override
    def __repr__(self) -> str:
        return f"[{self.a}, {self.b})"

    def __lt__(self, other: Interval, /) -> bool:
        if self.a < other.a:
            return True
        return self.b < other.b


def calc(code: str, location: int) -> int:
    g = {"acc": location}
    exec("\n".join(code), globals=g)
    return g["acc"]


def modify_input(input: str) -> str:
    lines = input.splitlines()
    for i, line in enumerate(lines):
        if "if" in line:
            lines[i] = line + " else acc"
    return "\n".join(lines)


def solve_a(input: str) -> int:
    input = modify_input(input)
    g = {"acc": 2026}
    exec(input, g)
    return g["acc"]


def calc_backwards(lhs: str, op: str, rhs: str, acc: Interval) -> Interval:
    match lhs, op, rhs:
        case ["acc", "+", v]:
            return acc.sub(int(v))
        case ["acc", "-", v]:
            return acc.add(int(v))
        case [v, "+", "acc"]:
            return acc.sub(int(v))
        case [v, "-", "acc"]:
            return acc.inv().add(int(v))
        case _:
            assert False


def exec_line_backwards(line: str, acc: Interval) -> list[Interval]:
    match line.split():
        case ["acc", "=", lhs, op, rhs]:
            return [calc_backwards(lhs, op, rhs, acc)]
        case ["acc", "=", lhs, op, rhs, "if", "acc", "<", lt]:
            _, r1 = acc.split(int(lt))
            acc2 = calc_backwards(lhs, op, rhs, acc)
            l2, _ = acc2.split(int(lt))
            ls = list[Interval]()
            if r1:
                ls.append(r1)
            if l2:
                ls.append(l2)
            return ls
        case ["acc", "=", lhs, op, rhs, "if", "acc", ">", gt]:
            l1, _ = acc.split(int(gt) + 1)
            acc2 = calc_backwards(lhs, op, rhs, acc)
            _, r2 = acc2.split(int(gt) + 1)
            ls = list[Interval]()
            if l1:
                ls.append(l1)
            if r2:
                ls.append(r2)
            return ls
        case args:
            assert False, f"Unexpected {args}"


def solve_b(input: str):
    lines = input.splitlines()

    intervals = [Interval(2026, 2027)]
    for line in lines[::-1]:
        nis = list[Interval]()
        for interval in intervals:
            nis += exec_line_backwards(line, interval)
        nis.sort()
        i = 0
        while i < len(nis) - 1:
            if intersection := nis[i].join(nis[i + 1]):
                nis[i] = intersection
                del nis[i + 1]
            i += 1
        intervals = nis

    ans = sum(i.len() for i in intervals)
    return ans


puzzle = Puzzle(2026, int("11"))
puzzle.answer_a = solve_a(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
