import functools
import re

from aocd.models import Puzzle
from util import Grid, Heap, Vec2

puzzle = Puzzle(2026, int("12"))


def solve(input: str):
    recursives: dict[str, Grid[str]] = {}
    mundanes: dict[str, Grid[str]] = {}

    for group in input.split("\n\n\n"):
        name_s, recursive_s, mundane_s = group.split("\n\n")
        [name] = re.findall(r'"(.*)"', name_s)
        recursives[name] = Grid.from_lines(recursive_s)
        mundanes[name] = Grid.from_lines(mundane_s)

    W = mundanes["T"].cols  # always square grids (hopefully)

    def dir_to_pos(dir: Vec2[int]):
        "Convert an entry side to a position"
        if dir == Vec2.up():
            return Vec2(W // 2, 0)
        elif dir == Vec2.down():
            return Vec2(W // 2, W - 1)
        elif dir == Vec2.left():
            return Vec2(0, W // 2)
        elif dir == Vec2.right():
            return Vec2(W - 1, W // 2)
        else:
            assert False

    @functools.cache
    def pathfind(
        name: str, level: int, start_dir: Vec2[int], end_dir: Vec2[int]
    ) -> int | None:
        """Recursive pathfind.

        All templates and mundanes can only enter in the center positions.

        Args:
            name: The name of the template
            level: How many times we should expand, >= 0
            start_dir: Where we should enter from
            end_dir: Where we should exit from

        Returns: The cost, if path exists
        """
        # We are on base atoms, we can move over ., not over #
        if level == -2:
            return 0 if name == "." else None

        # When we enter level -1, we should quit expanding templates
        g = recursives[name] if level >= 0 else mundanes[name]

        start = dir_to_pos(start_dir)
        end = dir_to_pos(end_dir)

        q = Heap([(0, start, start_dir)])
        visited = set[tuple[Vec2[int], Vec2[int]]]()

        while q:
            cost, pos, dir = q.pop()

            if (pos, dir) in visited:
                continue
            visited.add((pos, dir))

            if pos == end and dir == end_dir:
                return cost

            # Try moving from one side to the other ones, cost is recursive
            for to_dir in Vec2.delta_4():
                if to_dir == dir:
                    continue
                if (pos, to_dir) in visited:
                    continue
                dcost = pathfind(g[pos], level - 1, dir, to_dir)
                if dcost is None:
                    continue
                q.push((cost + dcost, pos, to_dir))

            # Try moving to the neighbouring square, always costs 1 regardless
            # of level
            npos = pos + dir
            if npos in g and (npos, -dir) not in visited:
                q.push((cost + 1, npos, -dir))

    return pathfind("T", 8, Vec2.left(), Vec2.right())


puzzle.answer_a = solve(puzzle.input_data)
