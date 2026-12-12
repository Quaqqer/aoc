from __future__ import annotations

import heapq
import math
import platform
import re
import subprocess
from collections import deque
from collections.abc import Callable, Iterable, Iterator, Sequence
from typing import (
    Literal,
    Protocol,
    Self,
    assert_never,
    cast,
    overload,
    override,
)

type IntSlice = slice[int | None, int | None, int | None]


class SupportsLT(Protocol):
    def __lt__(self, other: Self, /) -> bool: ...


type Coord = tuple[int, int]


DELTA_4: tuple[tuple[int, int], ...] = (-1, 0), (1, 0), (0, -1), (0, 1)
DELTA_8: tuple[tuple[int, int], ...] = (
    (-1, -1),
    (0, -1),
    (1, -1),
    (1, 0),
    (1, 1),
    (0, 1),
    (-1, 1),
    (-1, 0),
)


class Grid[T]:
    """A 2D grid of type T"""

    def __init__(self, cols: int, rows: int, _grid: list[list[T]]):
        self._cols: int = cols
        self._rows: int = rows
        # Index by _grid[y][x]
        self._grid: list[list[T]] = _grid
        self._hash: int | None = None

    def copy(self) -> Grid[T]:
        return Grid(cols=self._cols, rows=self._rows, _grid=[r[:] for r in self._grid])

    @override
    def __repr__(self) -> str:
        is_strs = all(isinstance(self[x, y], str) for x, y in self.coords())
        return "\n".join(
            ("" if is_strs else " ").join(
                v if isinstance(v := self[x, y], str) else repr(v)
                for x in range(self.cols)
            )
            for y in range(self.rows)
        )

    @property
    def cols(self) -> int:
        return self._cols

    @property
    def rows(self) -> int:
        return self._rows

    def is_inside(self, index: tuple[int, int]) -> bool:
        x, y = index
        return 0 <= x < self._cols and 0 <= y < self._rows

    def is_outside(self, index: tuple[int, int]) -> bool:
        return not self.is_inside(index)

    def __contains__(self, coord: Coord | Vec2[int]) -> bool:
        match coord:
            case Vec2(x, y):
                return self.is_inside((x, y))
            case int(_), int(_):
                return self.is_inside(coord)
            case coord:
                assert_never(coord)

    @overload
    def get(self, index: tuple[int, int], default: T) -> T: ...

    @overload
    def get(self, index: tuple[int, int], default: None = None) -> T | None: ...

    def get(self, index: tuple[int, int], default: T | None = None) -> T | None:
        """Get an item in the grid

        Args:
            x: The x position
            y: The y position

        Returns:
            The item
        """
        if index not in self:
            return default

        y, x = index

        return self._grid[y][x]

    def _set(self, x: int, y: int, v: T):
        """Set an item in the grid.

        Args:
            x: The x position
            y: The y position
            v: The value
        """
        self._grid[y][x] = v

    @overload
    def __getitem__(self, index: tuple[int, int] | Vec2[int]) -> T: ...

    @overload
    def __getitem__(self, index: tuple[slice, int] | tuple[int, slice]) -> list[T]: ...

    @overload
    def __getitem__(self, index: tuple[slice, slice]) -> Grid[T]: ...

    def __getitem__(
        self,
        index: tuple[int | IntSlice, int | IntSlice] | Vec2[int],
    ) -> T | list[T] | Grid[T]:
        """Get values in the grid

        Args:
            coord: (x, y) coordinate
        """
        match index:
            case int(x), int(y):
                return self._grid[y][x]
            case Vec2(x, y):
                return self._grid[y][x]
            case x, int(y):
                assert isinstance(x, slice)
                x_start = x.start if x.start is not None else 0
                x_stop = x.stop if x.stop is not None else self.cols
                x_step = x.step if x.step is not None else 1

                return [self._grid[y][xx] for xx in range(x_start, x_stop, x_step)]
            case int(x), y:
                assert isinstance(y, slice)
                y_start = y.start if y.start is not None else 0
                y_stop = y.stop if y.stop is not None else self.rows
                y_step = y.step if y.step is not None else 1

                return [self._grid[yy][x] for yy in range(y_start, y_stop, y_step)]
            case x, y:
                assert isinstance(x, slice) and isinstance(y, slice)
                x_start = x.start if x.start is not None else 0
                x_stop = x.stop if x.stop is not None else self.cols
                x_step = x.step if x.step is not None else 1
                if x_step < 0:
                    x_start, x_stop = x_stop - 1, x_start - 1

                y_start = y.start if y.start is not None else 0
                y_stop = y.stop if y.stop is not None else self.rows
                y_step = y.step if y.step is not None else 1
                if y_step < 0:
                    y_start, y_stop = y_stop - 1, y_start - 1

                return Grid[T].from_2d_list(
                    [
                        [self._grid[yy][xx] for xx in range(x_start, x_stop, x_step)]
                        for yy in range(y_start, y_stop, y_step)
                    ],
                )
            case args:
                assert_never(args)

    def __setitem__(
        self, index: tuple[int | IntSlice, int | IntSlice] | Vec2[int], v: T
    ) -> None:
        """Set an item in the grid

        Args:
            coord: (x, y) coordinate
            v: Value
        """
        self._hash = None

        match index:
            case int(x), int(y):
                self._set(x, y, v)
            case Vec2(x, y):
                self._set(x, y, v)
            case x, int(y):
                assert isinstance(x, slice)
                x_start = x.start if x.start is not None else 0
                x_stop = x.stop if x.stop is not None else self.cols
                x_step = x.step if x.step is not None else 1

                for xx in range(x_start, x_stop, x_step):
                    self._set(xx, y, v)
            case int(x), y:
                assert isinstance(y, slice)
                y_start = y.start if y.start is not None else 0
                y_stop = y.stop if y.stop is not None else self.rows
                y_step = y.step if y.step is not None else 1

                for yy in range(y_start, y_stop, y_step):
                    self._set(x, yy, v)
            case x, y:
                assert isinstance(x, slice) and isinstance(y, slice)
                x_start = x.start if x.start is not None else 0
                x_stop = x.stop if x.stop is not None else self.cols
                x_step = x.step if x.step is not None else 1

                y_start = y.start if y.start is not None else 0
                y_stop = y.stop if y.stop is not None else self.rows
                y_step = y.step if y.step is not None else 1

                for xx in range(x_start, x_stop, x_step):
                    for yy in range(y_start, y_stop, y_step):
                        self._set(xx, yy, v)
            case args:
                assert_never(args)

    def map[U](self, fn: Callable[[T], U]) -> Grid[U]:
        return Grid(
            self.cols,
            self.rows,
            [[fn(self[x, y]) for x in range(self.cols)] for y in range(self.rows)],
        )

    def map_with_pos[U](self, fn: Callable[[tuple[int, int], T], U]) -> Grid[U]:
        return Grid(
            self.cols,
            self.rows,
            [
                [fn((x, y), self[x, y]) for x in range(self.cols)]
                for y in range(self.rows)
            ],
        )

    def transpose(self) -> Grid[T]:
        return Grid(
            self.rows,
            self.cols,
            [[self[y, x] for y in range(self.rows)] for x in range(self.cols)],
        )

    @staticmethod
    def new_fill(fill: Callable[[], T], cols: int, rows: int) -> Grid[T]:
        return Grid[T].from_2d_list(
            [[fill() for _ in range(cols)] for _ in range(rows)]
        )

    @staticmethod
    def from_lines(s: str) -> Grid[str]:
        lines = s.splitlines()

        assert len(lines) > 0
        rows = len(lines)
        cols = len(lines[0])
        assert all(cols == len(l) for l in lines)

        return Grid(cols, rows, [[c for c in l] for l in lines])

    @staticmethod
    def from_2d_list(l: list[list[T]]) -> Grid[T]:
        assert len(l) > 0
        rows = len(l)
        cols = len(l[0])
        assert all(cols == len(ll) for ll in l)

        return Grid(cols, rows, [[c for c in ll] for ll in l])

    def dfs(
        self,
        start: tuple[int, int],
        visit: Callable[[tuple[int, int], T], bool | None],
        is_visitable: Callable[[tuple[int, int], T], bool],
    ):
        """DFS Search.

        Args:
            start: The start coordinate
            visit: On visit function, return true to finish
            is_visitable: If a position is visitable

        Returns:
            The searched for position
        """
        visited = {start}

        def _inner(coord: tuple[int, int]) -> tuple[int, int] | None:
            visited.add(coord)

            end = visit(coord, self[coord])

            if end:
                return coord

            for n in self.neighbours4(coord):
                if n not in visited and is_visitable(coord, self[coord]):
                    res = _inner(coord)

                    if res is not None:
                        return res

        return _inner(start)

    def find(
        self, f: Callable[[tuple[int, int], T], bool]
    ) -> Iterator[tuple[int, int]]:
        for x in range(self.cols):
            for y in range(self.rows):
                v = self[x, y]
                if f((x, y), v):
                    yield x, y

    def find_value(self, v: T) -> Iterator[tuple[int, int]]:
        return self.find(lambda _, vv: v == vv)

    def neighbours4(
        self, coord: tuple[int, int], inside: bool = True
    ) -> Iterator[tuple[int, int]]:
        x, y = coord

        for dx, dy in DELTA_4:
            if dx == dy == 0:
                continue

            nx = x + dx
            ny = y + dy

            if (not inside) or self.is_inside((nx, ny)):
                yield nx, ny

    def neighbours8(
        self, coord: tuple[int, int], inside: bool = True
    ) -> Iterator[tuple[int, int]]:
        x, y = coord

        for dx, dy in DELTA_8:
            nx = x + dx
            ny = y + dy

            if (not inside) or self.is_inside((nx, ny)):
                yield nx, ny

    def coords(self) -> Iterator[tuple[int, int]]:
        for x in range(self.cols):
            for y in range(self.rows):
                yield x, y

    def values(self) -> Iterator[T]:
        for x, y in self.coords():
            yield self[x, y]

    def __iter__(self):
        return self.coords()

    @override
    def __hash__(self) -> int:
        if self._hash is not None:
            return self._hash
        self._hash = hash(tuple(tuple(c for c in r) for r in self._grid))
        return self._hash

    @override
    def __eq__(self, other: object):
        if self is other:
            return True

        if not isinstance(other, Grid):
            return False

        if self.cols != other.cols or self.rows != other.rows:
            return False

        for pos in self:
            if self[pos] != other[pos]:
                return False

        return True

    def mirror(self, axis: Literal["x", "y"]) -> Grid[T]:
        match axis:
            case "x":
                return self[:, ::-1]
            case "y":
                return self[::-1, :]

    def rotate_right(self) -> Grid[T]:
        return Grid[T].from_2d_list(
            [
                [self[y, self.cols - 1 - x] for x in range(self.cols)]
                for y in range(self.rows)
            ]
        )

    def rotate_left(self) -> Grid[T]:
        return Grid[T].from_2d_list(
            [
                [self[self.rows - 1 - y, x] for x in range(self.cols)]
                for y in range(self.rows)
            ]
        )


def clear_term():
    print("\033[2J")


def print_set_grid(
    grid: set[tuple[int, int]] | dict[tuple[int, int], str | int],
    empty: str = ".",
    min_x: int | None = None,
    min_y: int | None = None,
    max_x: int | None = None,
    max_y: int | None = None,
):
    xs, ys = zip(*grid)
    minx: int = min(xs) if min_x is None else min_x
    maxx: int = max(xs) if max_x is None else max_x - 1
    miny: int = min(ys) if min_y is None else min_y
    maxy: int = max(ys) if max_y is None else max_y - 1

    if isinstance(grid, set):

        def get(k: tuple[int, int]):
            return "█" if k in grid else empty
    else:

        def get(k: tuple[int, int]):
            return str(grid.get(k, empty))

    lines: list[str] = []
    for y in range(miny, maxy + 1):
        line = ""
        for x in range(minx, maxx + 1):
            line += get((x, y))
        lines.append(line)
    print("\n".join(lines))


def print_grid(grid: Sequence[Sequence[str | int]], transpose: bool = False):
    if not transpose:
        for line in grid:
            print("".join(map(str, line)))
    else:
        for y in range(len(grid[0])):
            for x in range(len(grid)):
                print(grid[x][y], end="")
            print()


def ints(src: str | Iterable[str]) -> list[int]:
    match src:
        case str(s):
            return list(map(int, re.findall(r"[+-]?\d+", s)))
        case src:
            assert hasattr(src, "__iter__")
            return list(map(int, src))


class Range:
    """Range [start, end)"""

    def __init__(self, start: int, end: int):
        assert start < end
        self.start: int = start
        self.end: int = end

    def overlap(self, other: Range) -> Range | None:
        ostart = max(self.start, other.start)
        oend = min(self.end, other.end)

        if ostart < oend:
            return Range(ostart, oend)

    def __add__(self, v: int) -> Range:
        return Range(self.start + v, self.end + v)

    def __sub__(self, v: int) -> Range:
        return self + (-v)

    @override
    def __repr__(self) -> str:
        return f"{self.start}..{self.end}"

    def len(self) -> int:
        return self.end - self.start

    def __contains__(self, v: int) -> bool:
        return self.start <= v < self.end

    def __iter__(self):
        return range(self.start, self.end)


def unindent(s: str) -> str:
    return "\n".join(l.lstrip() for l in s.splitlines())


def transpose[T](a: Sequence[Sequence[T]]) -> tuple[tuple[T, ...], ...]:
    return tuple(zip(*a))


def modular_inverse(a: int, m: int) -> int | None:
    """Calculate the modular inverse of a % m, extended euclidean algorithm

    `a` and `m` must be coprime

    Complexity O(min(log(a), log(m))
    """
    t, nt = 0, 1
    r, nr = m, a

    while nr != 0:
        q = r // nr
        t, nt = nt, t - q * nt
        r, nr = nr, r - q * nr

    if r > 1:
        return None

    return t


def chinese_remainder(congruences: list[tuple[int, int]]) -> tuple[int, int]:
    """Calculate the chinese remainder of a list of congruences.

    Args:
        congruences:
            A list of congruences. All moduli must be coprime.

            For example: `[(3, 5), (5, 7)]`

    Returns:
        The chinese remainder
    """
    M = math.prod(m for _, m in congruences)
    solution = 0
    for a, m in congruences:
        Mi = M // m
        Ni = modular_inverse(Mi, m)
        assert Ni is not None
        solution = (solution + a * Mi % M * Ni) % M

    return solution, M


def flatten[T](iter: Iterable[Iterable[T]]) -> list[T]:
    return [v for iter2 in iter for v in iter2]


def shoelace(points: list[Coord]) -> int:
    return (
        sum(
            ax * by - ay * bx
            for (ax, ay), (bx, by) in zip(points, points[1:] + [points[0]])
        )
        // 2
    )


class Vec2[T: int | float]:
    @overload
    def __init__(self, x: T, y: T) -> None: ...

    @overload
    def __init__(self, x: tuple[T, T]) -> None: ...

    def __init__(self, x: T | tuple[T, T], y: T | None = None):
        match (x, y):
            case ((xx, yy), None):
                self.__x: T = cast(T, xx)
                self.__y: T = cast(T, yy)
            case (x, y):
                self.__x: T = cast(T, x)
                self.__y: T = cast(T, y)
            case p:  # pyright: ignore[reportUnnecessaryComparison]
                assert_never(p)

    __match_args__ = ("x", "y")

    @property
    def x(self) -> T:
        return self.__x

    @property
    def y(self) -> T:
        return self.__y

    def __add__(self, other: Vec2[T]) -> Vec2[T]:
        return Vec2(self.__x + other.__x, self.__y + other.__y)  # pyright: ignore[reportReturnType]

    def __sub__(self, other: Vec2[T]) -> Vec2[T]:
        return Vec2(self.__x - other.__x, self.__y - other.__y)  # pyright: ignore[reportReturnType]

    def __mul__(self, other: Vec2[T]) -> Vec2[T]:
        return Vec2(self.__x * other.__x, self.__y * other.__y)  # pyright: ignore[reportReturnType]

    def __div__(self, other: Vec2[T]) -> Vec2[float]:
        return Vec2(self.__x / other.__x, self.__y / other.__y)

    def __floordiv__(self, other: Vec2[int] | int) -> Vec2[int]:
        match other:
            case int(v):
                return Vec2(self.__x // v, self.__y // v)  # pyright: ignore[reportReturnType]
            case Vec2(x, y):
                return Vec2(self.__x // x, self.__y // y)  # pyright: ignore[reportReturnType]

    def __lt__(self, other: Vec2[T]) -> bool:
        return self.to_tuple() < other.to_tuple()

    def __le__(self, other: Vec2[T]) -> bool:
        return self.to_tuple() <= other.to_tuple()

    def __neg__(self) -> Vec2[T]:
        return Vec2(-self.x, -self.y)  # pyright: ignore[reportReturnType]

    @override
    def __eq__(self, other: object) -> bool:
        if not isinstance(other, Vec2):
            return False

        return self.to_tuple() == other.to_tuple()

    @override
    def __ne__(self, other: object) -> bool:
        return not (self == other)

    def __ge__(self, other: Vec2[T]) -> bool:
        return self.to_tuple() >= other.to_tuple()

    def __gt__(self, other: Vec2[T]) -> bool:
        return self.to_tuple() > other.to_tuple()

    def __abs__(self) -> Vec2[T]:
        return Vec2(cast(T, abs(self.__x)), cast(T, abs(self.__y)))

    @override
    def __hash__(self) -> int:
        return hash(self.to_tuple())

    @override
    def __repr__(self) -> str:
        return f"Vec2({self.__x}, {self.__y})"

    def to_tuple(self) -> tuple[T, T]:
        return (self.__x, self.__y)

    @property
    def tup(self) -> tuple[T, T]:
        return (self.__x, self.__y)

    @staticmethod
    def from_tuple(tup: tuple[T, T]) -> Vec2[T]:
        return Vec2(*tup)

    def length(self) -> float:
        return math.hypot(self.__x, self.__y)

    def distance(self, other: Vec2[T]) -> float:
        return (other - self).length()

    def manhattan(self) -> T:
        return cast(T, abs(self.__x) + abs(self.__y))

    def updated(self, x: int | None = None, y: int | None = None):
        return Vec2(
            self.x if x is None else x,
            self.y if y is None else y,
        )

    def rot_r(self, y_down: bool = True) -> Vec2[T]:
        if not y_down:
            return Vec2(self.y, -self.x)  # pyright: ignore[reportReturnType]

        return Vec2(-self.y, self.x)  # pyright: ignore[reportReturnType]

    def rot_l(self, y_down: bool = True) -> Vec2[T]:
        if not y_down:
            return Vec2(-self.y, self.x)  # pyright: ignore[reportReturnType]

        return Vec2(self.y, -self.x)  # pyright: ignore[reportReturnType]

    @staticmethod
    def delta_4() -> tuple[Vec2[int], ...]:
        return (Vec2(1, 0), Vec2(0, 1), Vec2(-1, 0), Vec2(0, -1))

    @staticmethod
    def delta_8() -> tuple[Vec2[int], ...]:
        return (
            Vec2(1, 0),
            Vec2(1, 1),
            Vec2(0, 1),
            Vec2(-1, 1),
            Vec2(-1, 0),
            Vec2(-1, -1),
            Vec2(0, -1),
            Vec2(1, -1),
        )

    @staticmethod
    def up() -> Vec2[int]:
        return Vec2(0, -1)

    @staticmethod
    def down() -> Vec2[int]:
        return Vec2(0, 1)

    @staticmethod
    def left() -> Vec2[int]:
        return Vec2(-1, 0)

    @staticmethod
    def right() -> Vec2[int]:
        return Vec2(1, 0)


class Vec3[T: int | float]:
    def __init__(self, x: T, y: T, z: T):
        self.__x = x
        self.__y = y
        self.__z = z

    @property
    def x(self) -> T:
        return self.__x

    @property
    def y(self) -> T:
        return self.__y

    @property
    def z(self) -> T:
        return self.__z

    def __add__(self, other: Vec3[T]) -> Vec3[T]:
        return Vec3(self.__x + other.__x, self.__y + other.__y, self.__z + other.__z)  # pyright: ignore[reportReturnType]

    def __sub__(self, other: Vec3[T]) -> Vec3[T]:
        return Vec3(self.__x - other.__x, self.__y - other.__y, self.__z - other.__z)  # pyright: ignore[reportReturnType]

    def __neg__(self) -> Vec3[T]:
        return Vec3(-self.__x, -self.__y, -self.__z)  # pyright: ignore[reportReturnType]

    def __mul__(self, other: Vec3[T]) -> Vec3[T]:
        return Vec3(self.__x * other.__x, self.__y * other.__y, self.__z * other.__z)  # pyright: ignore[reportReturnType]

    def __div__(self, other: Vec3[T]) -> Vec3[float]:
        return Vec3(self.__x / other.__x, self.__y / other.__y, self.__z / other.__z)

    def __floordiv__(self, other: Vec3[int]) -> Vec3[int]:
        return Vec3(self.__x // other.__x, self.__y // other.__y, self.__z // other.__z)  # pyright: ignore[reportReturnType]

    def __lt__(self, other: Vec3[T]) -> bool:
        return self.to_tuple() < other.to_tuple()

    def __le__(self, other: Vec3[T]) -> bool:
        return self.to_tuple() <= other.to_tuple()

    @override
    def __eq__(self, other: object) -> bool:
        if not isinstance(other, Vec3):
            return False

        return self.to_tuple() == other.to_tuple()

    @override
    def __ne__(self, other: object) -> bool:
        return not (self == other)

    def __ge__(self, other: Vec3[T]) -> bool:
        return self.to_tuple() >= other.to_tuple()

    def __gt__(self, other: Vec3[T]) -> bool:
        return self.to_tuple() > other.to_tuple()

    def __abs__(self) -> Vec3[float]:
        return Vec3(abs(self.__x), abs(self.__y), abs(self.__z))

    @override
    def __hash__(self) -> int:
        return hash(self.to_tuple())

    @override
    def __repr__(self) -> str:
        return f"Vec3({self.__x}, {self.__y}, {self.__z})"

    def to_tuple(self) -> tuple[T, T, T]:
        return (self.__x, self.__y, self.__z)

    @staticmethod
    def from_tuple(tup: tuple[T, T, T]) -> Vec3[T]:
        return Vec3(*tup)

    def length(self) -> float:
        return math.hypot(self.__x, self.__y, self.__z)

    def distance(self, other: Vec3[T]) -> float:
        return (other - self).length()

    def manhattan(self) -> T:
        return cast(T, abs(self.__x) + abs(self.__y) + abs(self.__z))

    def updated(self, x: int | None = None, y: int | None = None, z: int | None = None):
        return Vec3(
            self.x if x is None else x,
            self.y if y is None else y,
            self.z if z is None else z,
        )


def sign(a: float) -> int:
    if a < 0:
        return -1
    if a > 0:
        return 1
    return 0


def spaceship[T: int | float](a: T, b: T) -> int:
    return sign(a - b)  # ty: ignore[unsupported-operator]


def chunk[T](
    iterable: Iterable[T], size: int, throw_on_cut: bool = True
) -> Iterable[tuple[T, ...]]:
    l: list[T] = []

    it = iter(iterable)

    while True:
        try:
            v = next(it)

            l.append(v)

            if len(l) == size:
                yield tuple(l)
                l.clear()
        except StopIteration:
            if throw_on_cut and l != []:
                raise RuntimeError("Could not split iterable into equal sized chunks")
            break


def sliding_window[T](iterable: Iterable[T], size: int) -> Iterable[tuple[T, ...]]:
    window: deque[T] = deque()

    it = iter(iterable)

    while True:
        try:
            v = next(it)
            window.append(v)

            if len(window) > size:
                _ = window.popleft()

            if len(window) == size:
                yield tuple(window)
        except StopIteration:
            break


class Heap[T: SupportsLT]:
    def __init__(self, iterable: Iterable[T] | None = None):
        self.__queue = list(iterable) if iterable is not None else []
        heapq.heapify(self.__queue)

    def push(self, v: T):
        heapq.heappush(self.__queue, v)

    def pop(self) -> T:
        return heapq.heappop(self.__queue)

    def __bool__(self) -> bool:
        return len(self.__queue) != 0

    @override
    def __repr__(self) -> str:
        if self.__queue:
            return f"Heap([{self.__queue[0]}])"
        else:
            return "Heap([])"


class Mat:
    """A matrix superior to numpy because it doesn't overflow"""

    def __init__(self, values: list[list[int]]):
        self.values: list[list[int]] = values

        self.rows: int = len(self.values)
        self.cols: int = len(self.values[0])

    @override
    def __repr__(self) -> str:
        col_widths = [
            max(len(str(self[y, x])) for y in range(self.rows))
            for x in range(self.cols)
        ]

        return (
            "["
            + "\n ".join(
                "["
                + ", ".join(
                    str(self[y, x]).rjust(col_widths[x]) for x in range(self.cols)
                )
                + "]"
                for y in range(self.rows)
            )
            + "]"
        )

    def __matmul__(self, other: Mat) -> Mat:
        cols = other.cols
        rows = self.rows

        result = Mat([[0 for _ in range(cols)] for _ in range(rows)])

        for x in range(cols):
            for y in range(rows):
                n = len(self.values[y])
                assert len(other.values) == n

                for i in range(n):
                    result[y, x] += self[y, i] * other[i, x]

        return result

    def __mod__(self, mod: int) -> Mat:
        return Mat([[(v % mod) for v in row] for row in self.values])

    def pow_mod(self, n: int, mod: int) -> Mat:
        assert n >= 0

        if n == 0:
            return Mat([[1, 0], [0, 1]])

        res = self.pow_mod(n // 2, mod)

        if n % 2 == 0:
            return (res @ res) % mod
        else:
            return (res @ res @ self) % mod

    def __mul__(self, scalar: int) -> Mat:
        return Mat([[v * scalar for v in row] for row in self.values])

    def det(self) -> int:
        assert self.cols == 2 and self.rows == 2
        return self[0, 0] * self[1, 1] - self[0, 1] * self[1, 0]

    def modular_inverse(self, mod: int) -> Mat:
        assert self.cols == 2 and self.rows == 2
        return Mat([[self[1, 1], -self[0, 1]], [-self[1, 0], self[0, 0]]]) * pow(
            self.det(), -1, mod
        )

    def __getitem__(self, coord: tuple[int, int]) -> int:
        y, x = coord
        return self.values[y][x]

    def __setitem__(self, coord: tuple[int, int], v: int):
        y, x = coord
        self.values[y][x] = v


class UnionFind[T]:
    def __init__(self):
        self.__parent: dict[T, T] = {}
        self.__rank: dict[T, int] = {}

    def __ensure_exists(self, v: T):
        if v not in self.__parent:
            self.__parent[v] = v
            self.__rank[v] = 0

    def find(self, v: T) -> T:
        self.__ensure_exists(v)

        if self.__parent[v] == v:
            return v

        parent = self.find(self.__parent[v])
        self.__parent[v] = parent
        return parent

    def union(self, l: T, r: T):
        self.__ensure_exists(l)
        self.__ensure_exists(r)

        l = self.find(l)
        r = self.find(r)

        if l != r:
            if self.__rank[l] < self.__rank[r]:
                l, r = r, l

            self.__parent[r] = l

            if self.__rank[l] == self.__rank[r]:
                self.__rank[l] += 1

    def copy(self) -> UnionFind[T]:
        uf = UnionFind[T]()
        uf.__parent = self.__parent.copy()
        uf.__rank = self.__rank.copy()
        return uf


def copy(text: str):
    system = platform.system()
    match system:
        case "Darwin":
            p = subprocess.Popen(["pbcopy"], stdin=subprocess.PIPE)
            _, _ = p.communicate(input=text.encode("utf-8"))
            _ = p.wait()
        case "Linux":
            p = subprocess.Popen(["wl-copy"], stdin=subprocess.PIPE)
            _, _ = p.communicate(input=text.encode("utf-8"))
            _ = p.wait()
        case _:
            raise RuntimeError(f"Copying to clipboard on {system} is unimplemented.")


def cpp[T](v: T) -> T:
    text = str(v)
    copy(text)
    print(text)
    return v
