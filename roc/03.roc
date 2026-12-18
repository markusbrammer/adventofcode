import Util

import "./inputs/03.txt" as puzzle_input : Str

main! = |_| {
    echo!("Part 1: ${part1(puzzle_input).to_str()}\n")
    echo!("Part 2: ${part2(puzzle_input).to_str()}")
    Ok({})
}

part1 = |input| input |> parse |> count_squares()

# Counting would be faster but I like the elegance of this.
part2 = |input| {
    trees = parse(input)
    count_squares(trees) + count_rotated_squares(trees)
}

parse = |input|
    input 
    |> Str.trim()
    |> Str.split_on("\n")
    |> List.fold_with_index(Dict.empty(), |trees, str, row|
        str
        |> Str.to_utf8()
        |> List.fold_with_index(trees, |trees_prime, c, col| match c {
            '#' => trees_prime |> Dict.update(row, |s| Ok(s.ok_or(Set.empty()).insert(col)))
            _ => trees_prime
        }))


count_squares = |trees| {
    aux = |total, ts| match ts {
        [] => total
        [(r1, c1), .. as ts_rest] => 
            match ts_rest.keep_if(|(r2, c2)| r1 == r2 and c2 > c1) {
                [] => aux(total, ts_rest)
                neighbors => 
                    neighbors 
                    |> List.fold(total, |count, (_, c2)| {
                        diff = c2 - c1
                        p1 = (r1 + diff, c1)
                        p2 = (r1 + diff, c2)

                        if (ts_rest.contains(p1) and ts_rest.contains(p2)) {
                            count + 1
                        } else {
                            count
                        }
                    })
                    |> aux(ts_rest)
            }
    }

    aux(0, trees)
}

count_rotated_squares = |trees| {
    aux = |total, ts| match ts {
        [] => total
        [(r1, c1), .. as ts_rest] => 
            match ts.keep_if(|(r2, c2)| r1 < r2 and c1 > c2) {
                [] => aux(total, ts_rest)
                candidates => 
                    candidates
                    |> List.fold(total, |count, (r2, c2)| {
                        diff_r = r2 - r1
                        diff_c = c1 - c2
                        (r3, c3) = (r2 + diff_c, c2 + diff_r)
                        p4 = (r3 - diff_r, c3 + diff_c)
                        if (trees.contains((r3, c3)) and trees.contains(p4)) {
                            count + 1
                        } else {
                            count
                        }
                    })
                    |> aux(ts_rest)
            }
    }

    aux(0, trees)
}
# parse = |input|
#     input 
#     |> Str.trim()
#     |> Str.split_on("\n")
#     |> List.fold_with_index([], |trees, str, row|
#         str
#         |> Str.to_utf8()
#         |> List.fold_with_index(trees, |trees_prime, c, col| match c {
#             '#' => trees_prime.append((row.to_i32_wrap(), col.to_i32_wrap()))
#             _ => trees_prime
#         }))
#
# count_squares = |trees| {
#     aux = |total, ts| match ts {
#         [] => total
#         [(r1, c1), .. as ts_rest] => 
#             match ts_rest.keep_if(|(r2, c2)| r1 == r2 and c2 > c1) {
#                 [] => aux(total, ts_rest)
#                 neighbors => 
#                     neighbors 
#                     |> List.fold(total, |count, (_, c2)| {
#                         diff = c2 - c1
#                         p1 = (r1 + diff, c1)
#                         p2 = (r1 + diff, c2)
#
#                         if (ts_rest.contains(p1) and ts_rest.contains(p2)) {
#                             count + 1
#                         } else {
#                             count
#                         }
#                     })
#                     |> aux(ts_rest)
#             }
#     }
#
#     aux(0, trees)
# }
#
# # Very slow.
# # Maybe use a dictionary row -> col set
# count_rotated_squares = |trees| {
#     aux = |total, ts| match ts {
#         [] => total
#         [(r1, c1), .. as ts_rest] => 
#             match ts.keep_if(|(r2, c2)| r1 < r2 and c1 > c2) {
#                 [] => aux(total, ts_rest)
#                 candidates => 
#                     candidates
#                     |> List.fold(total, |count, (r2, c2)| {
#                         diff_r = r2 - r1
#                         diff_c = c1 - c2
#                         (r3, c3) = (r2 + diff_c, c2 + diff_r)
#                         p4 = (r3 - diff_r, c3 + diff_c)
#                         if (trees.contains((r3, c3)) and trees.contains(p4)) {
#                             count + 1
#                         } else {
#                             count
#                         }
#                     })
#                     |> aux(ts_rest)
#             }
#     }
#
#     aux(0, trees)
# }
    

# parse = |input| 
#     input 
#     |> Str.trim() 
#     |> Str.split_on("\n")
#     |> List.fold_with_index([], |ts, s, r| 
#         s 
#         |> Str.to_utf8 
#         |> List.fold_with_index([], |cs, e, c| match e {
#             '.' => cs
#             '#' => cs.append(c)
#             _ => crash "unexpected character ${e.to_str()}"
#         })
#         |> Util.all_pairs_list()
#         |> ts.append())
#
# count_squares = |rows| {
#     count_squares_aux = |total, ri, rs| match rs {
#         [] => total
#         [pairs_row, .. as rs_rest] =>
#             pairs_row
#             |> List.fold(total, |count, (c1, c2) as pair| {
#                 dist = c2 - c1
#                 match rs_rest.get(dist - 1) {
#                     Ok(r) if r.contains(pair) => count + 1
#                     _ => count
#                 }
#             })
#             |> count_squares_aux(ri + 1, rs_rest)
#     }
#
#     count_squares_aux(0, 0, rows)
# }

example1 = { input: "#...#\n.....\n.....\n.....\n#...#", part1: 1 }
example2 = { input: ".#..#\n.....\n.....\n.#..#\n.....", part1: 1 }
example3 = { input: ".....\n.....\n.##..\n.##..\n.....", part1: 1 }
example4 = { input: "#.###\n.##.#\n##.##\n.#.#.\n.##.#", part1: 1 }
example5 = { input: "#..#\n.##.\n.##.\n#..#", part1: 2 }
example6 = { input: "#...#\n.....\n..#.#\n.....\n#.#.#", part1: 2 }
example7 = { input: "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#", part1: 2 }
example8 = { input: ".##..\n.##.#\n.....\n#.##.\n..##.", part1: 2 }
example9 = { input: "#.#.#\n.....\n#.#.#\n.....\n#.#.#", part1: 5 }
example10 = { input: "#####\n#####\n#####\n#####\n#####", part1: 30 }

expect part1(example1.input) == example1.part1
expect part1(example2.input) == example2.part1
expect part1(example3.input) == example3.part1
expect part1(example4.input) == example4.part1
expect part1(example5.input) == example5.part1
expect part1(example6.input) == example6.part1
expect part1(example7.input) == example7.part1
expect part1(example8.input) == example8.part1
expect part1(example9.input) == example9.part1
expect part1(example10.input) == example10.part1

example11 = { input: ".#...\n....#\n.....\n#....\n...#.", part2: 1 }
expect part2(example11.input) == example11.part2
