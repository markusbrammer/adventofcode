import math
import re
from collections import defaultdict
from pathlib import Path


def parse(input):
    cns = defaultdict(list)
    for line in input.splitlines():
        rgx = r"(\d+)-((?:\d+,?)+)"
        match = re.fullmatch(rgx, line)
        if not match:
            raise Exception(f"Couldn't parse {line!r}")

        l = int(match.group(1))
        rs = [int(n) for n in match.group(2).split(",")]

        cns[l].extend(rs)
        for r in rs:
            cns[r].append(l)

    return cns


def construct_grid(cns, n):
    grid = [[0] * n for _ in range(n)]

    corners = [id for id, ns in cns.items() if len(ns) == 2]
    node = corners[0]
    grid[0][0] = node
    placed = set([node])

    # Fill border.
    for i in range(1, n):
        ns = [n for n in cns[node] if len(cns[n]) <= 3 and n not in placed]
        node = ns[0]
        grid[0][i] = node
        placed.add(node)
    for i in range(1, n):
        ns = [n for n in cns[node] if len(cns[n]) <= 3 and n not in placed]
        node = ns[0]
        grid[i][n - 1] = node
        placed.add(node)
    node = corners[0]
    for i in range(1, n):
        ns = [n for n in cns[node] if len(cns[n]) <= 3 and n not in placed]
        node = ns[0]
        grid[i][0] = node
        placed.add(node)
    for i in range(1, n):
        ns = [n for n in cns[node] if len(cns[n]) <= 3 and n not in placed]
        if len(ns) == 0:
            break
        node = ns[0]
        grid[n - 1][i] = node
        placed.add(node)

    # Fill center.
    for r in range(1, n - 1):
        for c in range(1, n - 1):
            u = grid[r - 1][c]
            l = grid[r][c - 1]
            xs = [x for x in cns[u] if x in cns[l] and x not in placed]
            x = xs[0]
            grid[r][c] = x
            placed.add(x)

            assert c < n - 2 or grid[r][c + 1] in cns[x]
            assert r < n - 2 or grid[r + 1][c] in cns[x]

    return grid


def part1(input):
    cns = parse(input)
    n = math.isqrt(len(cns))
    grid = construct_grid(cns, n)
    return grid[n // 2][n // 2]


assert 6 == part1("7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3")


def find(id, grid):
    n = len(grid)
    for r in range(n):
        for c in range(n):
            if grid[r][c] == id:
                return (r, c)

    raise Exception(f"Couldn't find ID {id}")


def line_up(grid, z, c1, c2, c3):
    (x1, y1) = c1
    (x2, y2) = c2
    (x3, y3) = c3

    (r1, c1) = find(1, grid)
    (r2, c2) = find(2, grid)
    (r3, c3) = find(3, grid)
    (rz, cz) = find(z, grid)

    dry12 = (y2 - y1) // (r2 - r1) if r2 != r1 else 0
    dcx12 = (x2 - x1) // (c2 - c1) if c2 != c1 else 0
    dry13 = (y3 - y1) // (r3 - r1) if r3 != r1 else 0
    dcx13 = (x3 - x1) // (c3 - c1) if c3 != c1 else 0
    dry23 = (y3 - y2) // (r3 - r2) if r3 != r2 else 0
    dcx23 = (x3 - x2) // (c3 - c2) if c3 != c2 else 0

    rotate = not (
        (dry12 == dry13 or dry12 == 0 or dry13 == 0)
        and (dry12 == dry23 or dry12 == 0 or dry23 == 0)
        and (dry13 == dry23 or dry13 == 0 or dry23 == 0)
        and (dcx12 == dcx13 or dcx12 == 0 or dcx13 == 0)
        and (dcx12 == dcx23 or dcx12 == 0 or dcx23 == 0)
        and (dcx13 == dcx23 or dcx32 == 0 or dcx23 == 0)
    )

    if not rotate:
        dry = [d for d in [dry12, dry13, dry23] if d != 0][0]
        dcx = [d for d in [dcx12, dcx13, dcx23] if d != 0][0]
        assert abs(dry) == abs(dcx)

        xz = x1 + (cz - c1) * dcx
        yz = y1 + (rz - r1) * dry
        return (xz, yz)

    dcy12 = (y2 - y1) // (c2 - c1) if c2 != c1 else 0
    drx12 = (x2 - x1) // (r2 - r1) if r2 != r1 else 0
    dcy13 = (y3 - y1) // (c3 - c1) if c3 != c1 else 0
    drx13 = (x3 - x1) // (r3 - r1) if r3 != r1 else 0
    dcy23 = (y3 - y2) // (c3 - c2) if c3 != c2 else 0
    drx23 = (x3 - x2) // (r3 - r2) if r3 != r2 else 0

    assert (
        (dcy12 == dcy13 or dcy12 == 0 or dcy13 == 0)
        and (dcy12 == dcy23 or dcy12 == 0 or dcy23 == 0)
        and (dcy13 == dcy23 or dcy13 == 0 or dcy23 == 0)
        and (drx12 == drx13 or drx12 == 0 or drx13 == 0)
        and (drx12 == drx23 or drx12 == 0 or drx23 == 0)
        and (drx13 == drx23 or drx13 == 0 or drx23 == 0)
    )

    dcy = [d for d in [dcy12, dcy13, dcy23] if d != 0][0]
    drx = [d for d in [drx12, drx13, drx23] if d != 0][0]
    assert abs(dcy) == abs(drx)

    xz = x1 + (rz - r1) * drx
    yz = y1 + (cz - c1) * dcy
    return (xz, yz)


def part2_aux(input, z, c1, c2, c3):
    cns = parse(input)
    n = math.isqrt(len(cns))
    grid = construct_grid(cns, n)
    (x, y) = line_up(grid, z, c1, c2, c3)
    return f"{x},{y}"


assert "12,22" == part2_aux("7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3", 7, (11, 20), (10, 22), (12, 20))


def part2(input):
    return part2_aux(input, 2026, (47, 30), (29, 59), (56, 35))


if __name__ == '__main__':
    input_path = Path(__file__).parent / "input" / "06.txt"
    puzzle_input = input_path.read_text(encoding="utf-8").strip()
    print(f"part1: {part1(puzzle_input)}")
    print(f"part2: {part2(puzzle_input)}")
