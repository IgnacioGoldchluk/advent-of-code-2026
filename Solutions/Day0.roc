Day0 :: {}.{
	parse_input = |input| I64.from_str(input.trim())

	part1 = |input| parse_input(input)

	part2 = |input| parse_input(input).map_ok(|n| n * 2)
}

expect Day0.part1("123\n") == Ok(123)
expect Day0.part1("  -42 ") == Ok(-42)
expect Day0.part1("abc").is_err()
expect Day0.part2("123\n") == Ok(246)
expect Day0.part2("  -42 ") == Ok(-84)
expect Day0.part2("abc").is_err()
