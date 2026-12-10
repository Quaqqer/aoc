import itertools
import re
from collections import deque
from collections.abc import Sequence

from aocd.models import Puzzle
from util import ints

puzzle = Puzzle(2026, int("05"))


def press_btns(btns: Sequence[str]) -> int:
    display = "0"
    btns = [btn[1:-1] for btn in btns]

    for btn in btns:
        if re.fullmatch(r"\d", btn):
            if display == "0":
                display = btn
            else:
                display += btn
        elif re.fullmatch(r"\*\d", btn):
            display = str(int(btn[1:]) * int(display))
        elif re.fullmatch(r"\/\d", btn):
            display = str(int(display) // int(btn[1:]))
        elif re.fullmatch(r"\d->\d", btn):
            a, b = map(str, ints(btn))
            display = display.replace(a, b)
        elif btn == "oct":
            display = oct(int(display))[2:]
        elif btn == "bksp":
            display = display[:-1]
            if display == "":
                display = "0"
    return int(display)


def press_btn(display: str, btn: str) -> str:
    btn = btn[1:-1]
    if re.fullmatch(r"\d", btn):
        if display == "0":
            display = btn
        else:
            display += btn
    elif re.fullmatch(r"\*\d", btn):
        display = str(int(btn[1:]) * int(display))
    elif re.fullmatch(r"\/\d", btn):
        display = str(int(display) // int(btn[1:]))
    elif re.fullmatch(r"\d->\d", btn):
        a, b = map(str, ints(btn))
        display = display.replace(a, b)
    elif btn == "oct":
        display = oct(int(display))[2:]
    elif btn == "bksp":
        display = display[:-1]
        if display == "":
            display = "0"
    return display


def solve_b(input: str):
    buttons = input.split(" ")

    discovered = {"0"}
    q = deque(["0"])

    while q:
        display = q.popleft()

        for btn in buttons:
            res = press_btn(display, btn)
            if len(res) <= 4 and res not in discovered:
                discovered.add(res)
                q.append(res)
    return sum(int(d) for d in discovered)


def solve(input: str):
    combos: dict[int, tuple[str, ...]] = {}

    for btns in itertools.product(input.split(" "), repeat=3):
        combos[press_btns(btns)] = btns
    return sum(int(combo) for combo in combos)


puzzle.answer_a = solve(puzzle.input_data)
puzzle.answer_b = solve_b(puzzle.input_data)
