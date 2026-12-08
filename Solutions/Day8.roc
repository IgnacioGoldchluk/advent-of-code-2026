Day8 :: {}.{
	part1 = |input| {
		{ seed, start_pos, length } = parse(input)?
		seed_length = seed.len()

		(0..<length).iter().map(|offset| character_at(seed, start_pos + offset, seed_length))
			|> List.from_iter
			|> Str.from_utf8
	}
	part2 = |input| {
		{ seed, start_pos, length } = parse(input)?
		seed_length = seed.len()

		(0..<length).iter().map(|offset| character_at(seed, start_pos + 100000000000000 + offset, seed_length))
			|> List.from_iter
			|> Str.from_utf8
	}
}

iteration = |position, seed_length| {
	var $steps = 1
	target = (position - seed_length) * 2

	while ($steps * ($steps + 1)) < target {
		$steps = $steps + 1
	}

	$steps
}

character_at = |seed, position, seed_length| {
	if position <= seed_length {
		List.get(seed, position - 1) ?? crash "Unreachable"
	} else {
		step = iteration(position, seed_length)
		prev_length = seed_length + step * (step - 1) // 2
		prev_pos = 2 * step + prev_length - position
		character_at(seed, prev_pos, seed_length)
	}
}

parse = |input| match Str.trim(input) {
	"Seed: ${seed}\nPassword start: ${start}\nPassword length: ${pw_length}" => {
		start_pos = U64.from_str(start)?
		length = U64.from_str(pw_length)?
		Ok({ seed: Str.to_utf8(seed), start_pos, length })
	}
	_ => Err(InvalidInput)
}

expect {
	example = \\Seed: abcde
		\\Password start: 60
		\\Password length: 8

	Day8.part1(example).is_eq(Ok("dceacbed"))
}

expect {
	example = \\Seed: abcde
		\\Password start: 60
		\\Password length: 8

	Day8.part2(example).is_eq(Ok("edebcaac"))
}
