from aocd.models import Puzzle
from util import Grid, Heap, Vec2

puzzle = Puzzle(2026, int("10"))


def search_a(g: Grid[str], start: tuple[int, int]) -> tuple[int, tuple[int, int]]:
    q = Heap[tuple[int, tuple[int, int], tuple[tuple[int, int], ...]]](
        [(0, start, (start,))]
    )
    visited = {start}

    while q:
        cost, pos, path = q.pop()

        if g[pos] == "S":
            return cost, pos

        for n in g.neighbours4(pos):
            if g[n] == "#":
                continue

            if n not in visited:
                q.push((cost + 1, n, path + (n,)))
                visited.add(n)
    assert False


def search_costs(g: Grid[str], robo_dict: dict[Vec2[int], Vec2[int]]) -> Grid[int]:
    cost_grid = g.map(lambda _: -1)
    for goal in robo_dict.values():
        q = Heap([(0, goal)])
        visited = {goal}

        while q:
            cost, pos = q.pop()
            cost_grid[pos] = cost

            for n in map(Vec2, g.neighbours4(pos.tup)):
                if g[n] == "#":
                    continue

                if n in visited:
                    continue

                visited.add(n)
                q.push((cost + 1, n))
    return cost_grid


def search_b(g: Grid[str], robo_dict: dict[Vec2[int], Vec2[int]]) -> int:
    robo_starts, robo_goals = zip(*robo_dict.items())
    q = Heap[tuple[int, int, tuple[Vec2[int], ...]]]([(0, 0, robo_starts)])
    visited = {robo_starts}

    cost_grid = search_costs(g, robo_dict)

    def heur(robots: tuple[Vec2[int], ...]) -> int:
        return max(cost_grid[r] for r in robots)

    while q:
        _heur, cost, robots = q.pop()

        if robots == robo_goals:
            print(cost)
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
        s1 = 0
        robo_goals: dict[Vec2[int], Vec2[int]] = {}
        for robot in g.find_value("@"):
            cost, goal = search_a(g, robot)
            robo_goals[Vec2(robot)] = Vec2(goal)
            s1 += cost
        p1 *= s1
        p2 *= search_b(g, robo_goals)

    return p1, p2


puzzle.answer_a, puzzle.answer_b = solve(puzzle.input_data)
