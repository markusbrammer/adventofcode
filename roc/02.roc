import "./inputs/02.txt" as puzzle_input : Str

main! = |_| {
    echo!("Part 1: ${part1(puzzle_input).to_str()}\n")
    echo!("Part 2: ${part2(puzzle_input).to_str()}")
    Ok({})
}

part1 = |input| input |> parse |> total_dist

# Counting would be faster but I like the elegance of this.
part2 = |input| input |> parse |> List.sort_reversed |> total_dist

parse = |input| input |> Str.trim() |> Str.to_utf8() |> List.map(to_waypoint)

# Having red being the highest value makes part 2 very elegant.
red_val = 5

to_waypoint : U8 -> I32
to_waypoint = |w| match w {
    'r' => red_val
    'o' => 0
    'y' => 1
    'g' => 2
    'b' => 3
    'v' => 4
    _ => crash "unknown waypoint: ${w.to_str()}"
}

# https://stackoverflow.com/a/14997413
pos_mod = |i, n| (i % n + n) % n

dist = |next, prev| match pos_mod(next - prev, 6) { 0 => 6, d => d }

step = |(total, prevW), w| (total + dist(w, prevW), w)

total_dist = |p| p |> List.fold((0, red_val), step) |>  (|(res,_)| res)

example1 = { input: "obbvb", part1: 16 }
example2 = { input: "roygbv", part1: 11 }
example3 = { input: "vbgyor", part1: 30 }
example4 = { input: "vvvvvv", part1: 35 }
expect part1(example1.input) == example1.part1
expect part1(example2.input) == example2.part1
expect part1(example3.input) == example3.part1
expect part1(example4.input) == example4.part1

example5 = { input: "rybryb", part2: 32 }
example6 = { input: "vrvbvg", part2: 33 }
example7 = { input: "groovyyoyo", part2: 55 }
example8 = { input: "roygbvroygbvroygbv", part2: 103 }
expect part2(example5.input) == example5.part2
expect part2(example6.input) == example6.part2
expect part2(example7.input) == example7.part2
expect part2(example8.input) == example8.part2
