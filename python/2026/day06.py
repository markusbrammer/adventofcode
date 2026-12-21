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


def line_up(grid, x, c1, c2, c3):
    # TODO Lock c1.
    pass


def part2_aux(input, x, c1, c2, c3):
    cns = parse(input)
    n = math.isqrt(len(cns))
    grid = construct_grid(cns, n)
    return line_up(grid, x, c1, c2, c3)


assert (12, 22) == part2_aux("7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3", 7, (11, 20), (10, 22), (12, 20))


def part2(input):
    return part2_aux(input, 2026, (47, 30), (29, 59), (56, 35))


if __name__ == '__main__':
    input_path = Path(__file__).parent / "input" / "06.txt"
    puzzle_input = input_path.read_text(encoding="utf-8").strip()
    print(f"part1: {part1(puzzle_input)}")
    print(f"part2: {part2(puzzle_input)}")
