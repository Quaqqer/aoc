from collections import defaultdict

from aocd.models import Puzzle

puzzle = Puzzle(2026, int("04"))


def required_length(barcode: str) -> int:
    for length in range(1, len(barcode)):
        d = defaultdict[int, set[str]](set)
        for i, v in enumerate(barcode):
            if v != "?":
                d[i % length] |= {v}
                if len(d[i % length]) > 1:
                    break
        else:
            return length
    return len(barcode)


puzzle.answer_a = sum(required_length(line) for line in puzzle.input_data.splitlines())
puzzle.answer_b = required_length("".join(puzzle.input_data.splitlines()))
