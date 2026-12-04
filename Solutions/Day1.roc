Day1 :: {}.{
	part1 = |input| {
		numbers = parse_numbers(input)?

		numbers
			|> frequencies
			|> Dict.to_list
			|> List.sort_by_reversed(|(_id, freq)| freq)
			|> List.take_first(3)
			|> List.fold(1, |acc, (id, _freq)| id * acc)
			|> U64.to_str
            |> Ok

	}

	part2 = |input| {
		numbers = parse_numbers(input)?

		numbers
			|> frequencies
			|> Dict.to_list
			|> List.sort_by(|(_id, freq)| freq)
			|> List.take_first(3)
			|> List.fold(1, |acc, (id, _freq)| id * acc)
			|> U64.to_str
            |> Ok
	}
}

parse_numbers = |input| {
	input |> Str.trim |> Str.split_on("\n") |> List.map_try(U64.from_str)
}

frequencies = |numbers| {
	List.fold(
		numbers,
		Dict.empty(),
		|freqs, id| {
			Dict.update(
				freqs,
				id,
				|current_freq| {
					match current_freq {
						Ok(num) => Ok(num + 1)
						Err(_) => Ok(1)
					}
				},
			)
		},
	)
}

test_input = \\57
	\\57
	\\55
	\\57
	\\76
	\\78
	\\57
	\\45
	\\43
	\\78
	\\43
	\\76
	\\43
	\\78
	\\57
	\\45
	\\57
	\\76
	\\43
	\\43
	\\76

expect Day1.part1(test_input).is_eq(Ok("186276"))
expect Day1.part2(test_input).is_eq(Ok("193050"))
