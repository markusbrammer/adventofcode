import math
import re
from collections import deque
from dataclasses import dataclass
from functools import cache
from pathlib import Path
from typing import Union


@dataclass(frozen=True)
class Num():
    value: int


@dataclass(frozen=True)
class Mul():
    factor: int


@dataclass(frozen=True)
class Div():
    divisor: int


@dataclass(frozen=True)
class Repl():
    old: int
    new: int


@dataclass(frozen=True)
class Oct:
    pass


@dataclass(frozen=True)
class Bksp:
    pass


Btn = Union[Num, Mul, Div, Repl, Oct, Bksp]


def parse_btn(s):
    if s == "[oct]":
        return Oct()

    if s == "[bksp]":
        return Bksp()

    match = re.fullmatch(r"\[(\d+)\]", s)
    if match:
        return Num(int(match.group(1)))

    match = re.fullmatch(r"\[\*(\d+)\]", s)
    if match:
        return Mul(int(match.group(1)))

    match = re.fullmatch(r"\[/(\d+)\]", s)
    if match:
        return Div(int(match.group(1)))

    match = re.fullmatch(r"\[(\d+)->(\d+)\]", s)
    if match:
        return Repl(int(match.group(1)), int(match.group(2)))

    raise Exception(f"Couldn't parse {s!r}")


def to_oct(n):
    res = 0
    i = 0
    j = 0
    while i <= math.log2(n):
        mask = 0b111 << i
        x = n & mask
        x = x >> i
        res += int(x) * (10 ** j)

        i += 3
        j += 1

    return res


def press(btn, n):
    if n == 0 and not (isinstance(btn, Num) or isinstance(btn, Repl)):
        return 0

    if isinstance(btn, Num):
        return n * 10 + btn.value
    if isinstance(btn, Mul):
        return n * btn.factor
    if isinstance(btn, Div):
        return n // btn.divisor
    if isinstance(btn, Repl):
        return int(str(n).replace(str(btn.old), str(btn.new)))
    if isinstance(btn, Oct):
        return to_oct(n)
    if isinstance(btn, Bksp):
        return n // 10


assert press(Num(3), 0) == 3
assert press(Num(3), 3) == 33
assert press(Mul(11), 0) == 0
assert press(Mul(11), 123) == 1353
assert press(Div(7), 118) == 16
assert press(Div(7), 16) == 2
assert press(Repl(1, 8), 101) == 808
assert press(Repl(0, 8), 0) == 8
assert press(Oct(), 123) == 173
assert press(Oct(), 173) == 255
assert press(Bksp(), 26) == 2
assert press(Bksp(), 2) == 0
assert press(Bksp(), 0) == 0


def press_all_buttons(btns, total_presses):
    def aux(n, presses_left, res):
        if presses_left <= 0:
            res.add(n)
            return

        for btn in btns:
            m = press(btn, n)
            aux(m, presses_left - 1, res)

    results = set()
    aux(0, total_presses, results)
    return sum(results)


def part1(input):
    btns = [parse_btn(s) for s in input.split(" ")]
    return press_all_buttons(btns, 3)


assert 4268 == part1("[9] [*9] [/2] [1->9] [oct] [bksp]")


def press_all_buttons_2(btns):
    res = set()
    q = deque([0])
    while q:
        n = q.popleft()
        res.add(n)
        for btn in btns:
            m = press(btn, n)
            if m < 10_000 and m not in res:
                q.append(m)

    return sum(res)


def part2(input):
    btns = [parse_btn(s) for s in input.split(" ")]
    return press_all_buttons_2(btns)


assert 35332647 == part2("[9] [*9] [/2] [1->9] [oct] [bksp]")


if __name__ == '__main__':
    input_path = Path(__file__).parent / "input" / "05.txt"
    puzzle_input = input_path.read_text(encoding="utf-8").strip()
    print(f"part1: {part1(puzzle_input)}")
    print(f"part2: {part2(puzzle_input)}")

