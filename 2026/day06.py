# 6   00:08:41   01:12:45
# what a delta

import functools
import itertools
import math
import random
import re
from collections import Counter, defaultdict, deque
from copy import copy, deepcopy
from dataclasses import dataclass
from random import sample

import util
from aocd.models import Puzzle
from util import Grid, Vec2, Vec3, cpp, ints

puzzle = Puzzle(2026, int("06"))


def remove_layer(edges: dict[str, set[str]]) -> dict[str, set[str]]:
    borders = {u for u, vs in edges.items() if len(vs) < 4}
    return {u: v - borders for u, v in edges.items() if u not in borders}


def solve_a(input: str):
    edges = defaultdict[str, set[str]](set)

    for line in input.splitlines():
        u, vs = line.split("-")
        vs = vs.split(",")

        for v in vs:
            edges[u].add(v)
            edges[v].add(u)

    w = int(math.sqrt(len(edges)))

    for _ in range(w // 2):
        edges = remove_layer(edges)
    return next(iter(edges))


def make_grid(input: str) -> Grid | None:
    edges = defaultdict[str, set[str]](set)

    for line in input.splitlines():
        up, vs = line.split("-")
        vs = vs.split(",")

        for v in vs:
            edges[up].add(v)
            edges[v].add(up)

    w = int(math.sqrt(len(edges)))

    corners = {u for u, vs in edges.items() if len(vs) < 3}
    first = corners.pop()
    g = Grid.new_fill(str, w, w)

    positions = {}
    g[0, 0] = first
    x, y = edges[first]
    g[0, 1] = x
    g[1, 0] = y
    positions[first] = 0, 0
    positions[g[0, 1]] = 0, 1
    positions[g[1, 0]] = 1, 0

    q = {g[0, 1], g[1, 0]}

    def try_place(u: str) -> bool:
        candidate_lists = []
        for v in edges[u]:
            if v in positions:
                candidate_lists.append(
                    {p for p in g.neighbours4(positions[v]) if g[p] == ""}
                )
        if candidate_lists:
            candidates = candidate_lists[0]
            for rest in candidate_lists[1:]:
                candidates &= rest
            if len(candidates) == 1:
                c = candidates.pop()
                g[c] = u
                positions[u] = c
                return True
        return False

    while q:
        placed = False
        for u in q:
            for v in edges[u]:
                if v in positions:
                    continue

                placed = try_place(v)
                if placed:
                    q |= {v}
                    break
            if placed:
                break
        if not placed:
            return g


def verify(g: Grid[str]) -> Vec2 | None:
    (x,) = g.find_value("1")
    (y,) = g.find_value("2")
    (z,) = g.find_value("3")

    x = Vec2(x)
    y = Vec2(y)
    z = Vec2(z)

    x_ex = Vec2(47, 30)
    y_ex = Vec2(29, 59)
    z_ex = Vec2(56, 35)

    if y - x == y_ex - x_ex and z - x == z_ex - x_ex:
        return x_ex - x


def solve_b(input: str):
    g = make_grid(input)
    assert g
    for _ in range(4):
        g = g.rotate_right()
        mx = g.mirror(axis="x")
        my = g.mirror(axis="y")
        mxy = g.mirror(axis="y").mirror(axis="x")
        gs = [g, mx, my, mxy]
        for g in gs:
            if d := verify(g):
                (u_2026,) = g.find_value("2026")
                x, y = (Vec2(u_2026) + d).tup
                return f"{x},{y}"


puzzle.answer_a = solve_a(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
