import "./inputs/01.txt" as puzzle_input : Str

main! = |_| {
    echo!("Part 1: ${part1(puzzle_input).to_str()}\n")
    echo!("Part 2: ${part2(puzzle_input).to_str()}")
    Ok({})
}

# List.keep_oks can also work here.
parse = |input| 
    input 
    |> Str.trim() 
    |> Str.split_on("\n") 
    |> List.map_try(U64.from_str) ?? crash "can't parse input"

sort = |parsed_input| 
    parsed_input
    |> List.fold(Dict.empty(), |counts, n| counts.update(n, |v| Ok(v.ok_or(0) + 1)))
    |> Dict.to_list
    |> List.sort_by(|(_, count)| count)
    |> List.map(|(n, _)| n)

part1 = |input| 
    input |> parse |> sort |> List.take_last(3) |> List.fold(1, U64.times)

part2 = |input| 
    input |> parse |> sort |> List.take_first(3) |> List.fold(1, U64.times)

example = {
    input: "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76",
    part1: 186276,
    part2: 193050
}

expect part1(example.input) == example.part1
expect part2(example.input) == example.part1
