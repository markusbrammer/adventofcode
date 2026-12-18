Util :: [].{
    # https://stackoverflow.com/a/14997413
    pos_mod = |i, n| (i % n + n) % n

    all_pairs_list = |list| {
        unique_pairs_helper = |acc, xs| match xs {
            [] => acc
            [x, .. as xs_rest] => 
                xs_rest 
                |> List.fold(acc, |acc_prime, y| acc_prime.append((x, y)))
                |> unique_pairs_helper(xs_rest)
        }

        unique_pairs_helper([], list)
    }
}

expect Util.all_pairs_list([1, 2, 3]) == [(1, 2), (1, 3), (2, 3)]
expect Util.all_pairs_list([4, 3, 1, 2]) == [(4, 3), (4, 1), (4, 2), (3, 1), (3, 2), (1, 2)]
expect Util.all_pairs_list([]) == []

module_name = "Util module"
