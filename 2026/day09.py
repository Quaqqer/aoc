# Today was hard! And very easy to make mistakes on.
# So everything is documented properly today 😅

from aocd.models import Puzzle
from util import Grid, UnionFind, Vec2

puzzle = Puzzle(2026, int("09"))

NEIGHS = {
    "|": [Vec2(0, -1), Vec2(0, 1)],
    "-": [Vec2(1, 0), Vec2(-1, 0)],
    "F": [Vec2(1, 0), Vec2(0, 1)],
    "7": [Vec2(-1, 0), Vec2(0, 1)],
    "L": [Vec2(0, -1), Vec2(1, 0)],
    "J": [Vec2(0, -1), Vec2(-1, 0)],
}


def print_grid(g: Grid[set[str]]):
    """Print the grid."""
    print(g.map(lambda vs: "." if len(vs) != 1 else next(iter(vs))))


def print_groups(g: Grid[set[str]], uf: UnionFind[Vec2[int]]):
    """Print the groups of tracks. Connected tracks should be part of the same group."""
    groups = dict[Vec2[int], str]()
    for p in map(Vec2, g):
        group = uf.find(p)
        if group in groups:
            continue
        groups[group] = str(len(groups))
    print(g.map_with_pos(lambda p, _: groups.get(uf.find(Vec2(p)), ".")))


UP = Vec2(0, -1)
DOWN = Vec2(0, 1)
LEFT = Vec2(-1, 0)
RIGHT = Vec2(1, 0)

UPS = set("F7|")
DOWNS = set("JL|")
LEFTS = set("-LF")
RIGHTS = set("-7J")


def choices(
    g: Grid[set[str]], p: Vec2[int], uf: UnionFind[Vec2[int]], part_b: bool
) -> set[str]:
    """Get the choices of tracks for a given node, with regards to neighbours.

    Args:
        g: The grid
        p: The position to check
        uf: The uf of track groups
        part_b: If we should solve part b

    Returns:
        The track choices for the node p
    """

    def get(p: Vec2[int]) -> set[str]:
        if p in g:
            return g[p]
        return set()

    v_up = p + UP
    v_down = p + DOWN
    v_left = p + LEFT
    v_right = p + RIGHT

    possibles = set[str]()

    # If we may connect to respective neighbouring nodes, taking the neighbours
    # track possibilities into account. Ex. if the one above could connect to us.
    m_up = bool(get(v_up) & UPS)
    m_down = bool(get(v_down) & DOWNS)
    m_left = bool(get(v_left) & LEFTS)
    m_right = bool(get(v_right) & RIGHTS)

    # If we could connect up and down, add |, etc.
    if m_up and m_down:
        possibles.add("|")
    if m_up and m_left:
        possibles.add("J")
    if m_up and m_right:
        possibles.add("L")
    if m_left and m_right:
        possibles.add("-")
    if m_left and m_down:
        possibles.add("7")
    if m_down and m_right:
        possibles.add("F")

    # If we MUST connect to a certain direction, ex. when we have a guaranteed
    # | above, we must connect to it.
    l_up = v_up in g and get(v_up) | UPS == UPS
    l_down = v_down in g and get(v_down) | DOWNS == DOWNS
    l_left = v_left in g and get(v_left) | LEFTS == LEFTS
    l_right = v_right in g and get(v_right) | RIGHTS == RIGHTS

    # Constrain to pieces that connect to the specific directions, if needed.
    if l_up:
        possibles &= DOWNS
    if l_down:
        possibles &= UPS
    if l_left:
        possibles &= RIGHTS
    if l_right:
        possibles &= LEFTS

    # In part b, remove possibilities that would create cycles. Special case
    # when we only have a single possibility, then we take that. I'm not sure
    # why it works, but it does.
    #
    # In this case it is required:
    # ```
    # F.7
    # IFJ
    # L.#
    # ```
    # They are already part of the same track group, because 0,0 must connect
    # to 0,1 and 0,2 too. So, J at 1,2 would connect something that is already
    # the same track group.
    if part_b:
        if len(possibles) == 1:
            return possibles

        cycles = set[str]()
        for possible in possibles:
            da, db = NEIGHS[possible]
            if uf.find(p + da) == uf.find(p + db):
                cycles.add(possible)
        possibles -= cycles
    return possibles


def solve(input: str, part_b: bool):
    def to_possibles(v: str) -> set[str]:
        "Convert the grid positions into a set of possibilities"
        if v == ".":
            return set(NEIGHS.keys())
        else:
            return {v}

    def unify(p: Vec2[int]):
        "Connect the track of position p to the surrounding track groups."
        (v,) = g[p]
        for delta in NEIGHS[v]:
            uf.union(p, p + delta)

    g = Grid.from_lines(input).map(to_possibles)

    uf = UnionFind[Vec2[int]]()
    for p in map(Vec2, g):
        vs = g[p]
        if len(vs) == 1 and vs != {"#"}:
            unify(p)

    changed = True
    while changed:
        changed = False
        for p in map(Vec2, g):
            # Already a placed track. Redoing this would not work because
            # choices take the track groups into account.
            if len(g[p]) == 1:
                continue

            cs = choices(g, p, uf, part_b)

            # If we constrain it further, unify track groups, and continue to
            # propagate constraints
            new = g[p] & cs
            if new != g[p]:
                changed = True
                g[p] = new
                if len(new) == 1:
                    unify(p)

    # print_grid(g)
    return score(g)


def score(g: Grid[set[str]]) -> int:
    s = 0
    for pos in g:
        x, y = pos
        factor = 1 + y + 1000 * x
        values = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}
        if len(g[pos]) != 1:
            continue
        (v,) = g[pos]
        if v in values:
            d = values[v] * factor
            s += d
    return s


puzzle.answer_a = solve(puzzle.input_data, False)
puzzle.answer_b = solve(puzzle.input_data, True)
