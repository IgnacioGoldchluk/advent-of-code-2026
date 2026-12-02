Day2 :: {}.{
	part1 = |input| {
		positions = to_positions(input)

		(_, total) = List.fold(
			positions,
			(0, 0),
			|(prev, acc), new| {
				# Same val -> add 6
				# Prev was larger -> diff from larger and add 1
				# Prev was smaller -> diff
				match (prev, new) {
					(x, y) if x == y => (x, acc + 6)
					(x, y) if x > y => (y, acc + (6 - x + y))
					(x, y) => (y, acc + (y - x))
				}
			},
		)

		total.to_str()
	}

	part2 = |input| {
		# We start at 'r'. Get the number for all the colors
		# Get the distance once to the furthest color and then multiply by 6
		freqs =
			input
				|> to_positions
				|> List.fold(
					[1, 0, 0, 0, 0, 0],
					|acc, pos| {
						acc.update(pos, |val| val + 1).ok_or([])
					},
				)

		(precalculated, valid_positions) = precalculate_repetitions(freqs)
		travel(0, valid_positions, precalculated).to_str()
	}

}

travel = |idx, freqs, total| {
	if List.count_if(freqs, |x| x != 0) < 2 {
		total
	} else {
		(new_idx, new_freqs) = furthest(idx, freqs)
		travel(new_idx, new_freqs.set(idx, 0).ok_or([]), total + distance(idx, new_idx))
	}
}

furthest = |idx, freqs| {
	new_idx =
		[0, 1, 2, 3, 4, 5]
			|> List.keep_if(|x| x != idx and List.get(freqs, x).is_eq(Ok(1)))
			|> List.sort_by_reversed(|x| distance(idx, x))
			|> List.get(0)
			|> Try.ok_or(0)

	(new_idx, freqs.set(idx, 0).ok_or([]))
}

distance = |src, dest| if src > dest {
	6 - src + dest
} else {
	dest - src
}

precalculate_repetitions = |frequencies| {
	frequencies
		|> List.fold_with_index(
			(0, frequencies),
			|(acc, freqs), elem, idx| {
				if elem > 1 {
					(acc + (elem - 1) * 6, freqs.set(idx, 1).ok_or([]))
				} else {
					(acc, freqs)
				}
			},
		)
}

to_positions : Str -> List(U64)
to_positions = |input| {
	input
		|> Str.trim
		|> Str.to_utf8
		|> List.map(
			|character| {
				match character {
					'r' => 0
					'o' => 1
					'y' => 2
					'g' => 3
					'b' => 4
					'v' => 5
					_ => 0
				}
			},
		)
}

expect Day2.part1("obbvb").is_eq("16")
expect Day2.part1("roygbv").is_eq("11")
expect Day2.part1("vbgyor").is_eq("30")
expect Day2.part1("vvvvvv").is_eq("35")
expect Day2.part2("rybryb").is_eq("32")
expect Day2.part2("vrvbvg").is_eq("33")
