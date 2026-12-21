from pathlib import Path
import copy


def validate_seq(seq, barcode):
    seq = copy.deepcopy(seq)

    for i in range(0, len(barcode)):
        i_seq = i % len(seq)
        if seq[i_seq] == "?":
            seq[i_seq] = barcode[i]
            if barcode[i] != "?" and i >= len(seq):
                i = 0
        elif barcode[i] == "?":
            continue
        elif seq[i_seq] != barcode[i]:
            return False

    return True


assert validate_seq(list("abc"), "abcabcabc")
assert validate_seq(list("ab?"), "abcab?")
assert not validate_seq(list("ab"), "abcab")


def find_shortest_seq(barcode):
    # Assumption: the sequence is always the start of the barcode.
    seq = []
    for i in range(0, len(barcode)):
        seq.append(barcode[i])

        if validate_seq(seq, barcode):
            return seq

    raise Exception(f"Couldn't find a sequence for {barcode}")


def part1(input):
    lines = input.splitlines()

    total = 0
    for line in lines:
        seq = find_shortest_seq(line)
        total += len(seq)

    print(total)
    return total


assert 16 == part1("rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???")


def part2(input):
    barcode = "".join(input.splitlines())
    seq = find_shortest_seq(barcode)
    return len(seq)


assert 16 == part2("rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r")


if __name__ == '__main__':
    input_path = Path(__file__).parent / "input" / "04.txt"
    puzzle_input = input_path.read_text(encoding="utf-8").strip()
    print(f"part1: {part1(puzzle_input)}")
    print(f"part2: {part2(puzzle_input)}")

