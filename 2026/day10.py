from aocd.models import Puzzle
from util import Grid, Heap, Vec2

puzzle = Puzzle(2026, int("10"))


def search_costs(g: Grid[str]) -> Grid[tuple[int, Vec2[int]]]:
    cost_grid: Grid[tuple[int, Vec2[int]]] = g.map(lambda _: (-1, Vec2(-1, -1)))
    for goal in map(Vec2, g.find_value("S")):
        q = Heap([(0, goal)])
        visited = {goal}

        while q:
            cost, pos = q.pop()
            cost_grid[pos] = cost, goal

            for n in map(Vec2, g.neighbours4(pos.tup)):
                if g[n] == "#":
                    continue

                if n in visited:
                    continue

                visited.add(n)
                q.push((cost + 1, n))
    return cost_grid


def search_b(g: Grid[str], cost_grid: Grid[tuple[int, Vec2[int]]]) -> int:
    robo_starts, robo_goals = zip(
        *((Vec2(p), cost_grid[p][1]) for p in g.find_value("@"))
    )
    q = Heap[tuple[int, int, tuple[Vec2[int], ...]]]([(0, 0, robo_starts)])
    visited = {robo_starts}

    def heur(robots: tuple[Vec2[int], ...]) -> int:
        return max(cost_grid[r][0] for r in robots)

    while q:
        _heur, cost, robots = q.pop()

        if robots == robo_goals:
            return cost

        for d in Vec2.delta_4():
            new_robots_l: list[Vec2[int]] = list(robots)
            for i, robot in enumerate(new_robots_l):
                if g[robot + d] != "#":
                    new_robots_l[i] = robot + d
            new_robots = tuple(new_robots_l)

            if new_robots not in visited:
                new_cost = cost + 1
                new_heur = new_cost + heur(new_robots)
                q.push((new_heur, new_cost, new_robots))
                visited.add(new_robots)
    assert False


def solve(input: str):
    p1 = 1
    p2 = 1
    for problem in input.split("\n\n"):
        g = Grid.from_lines(problem)
        cg = search_costs(g)
        p1 *= sum(cg[p][0] for p in g.find_value("@"))
        p2 *= search_b(g, cg)

    return p1, p2


puzzle.answer_a, puzzle.answer_b = solve(puzzle.input_data)
