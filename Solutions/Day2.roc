Day2 :: {}.{
	part1 = |input| {
		positions = to_positions(input)?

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

		Ok(total.to_str())
	}

	part2 = |input| {
	    positions = to_positions(input)?
		# We start at 'r'. Get the number for all the colors
		# Get the distance once to the furthest color and then multiply by 6
		freqs =List.fold(positions,
					[1, 0, 0, 0, 0, 0],
					|acc, pos| {
						acc.update(pos, |val| val + 1).ok_or([])
					},
				)

		(precalculated, valid_positions, _) = precalculate_repetitions(freqs)?
		total = travel(0, valid_positions, precalculated)?
		Ok(total.to_str())
	}

}

travel = |idx, freqs, total| {
	if List.count_if(freqs, |x| x != 0) < 2 {
		Ok(total)
	} else {
		(new_idx, new_freqs) = furthest(idx, freqs)?
		travel(new_idx, new_freqs.set(idx, 0)?, total + distance(idx, new_idx))
	}
}

furthest = |idx, freqs| {
	new_idx =
		[0, 1, 2, 3, 4, 5]
			|> List.keep_if(|x| x != idx and List.get(freqs, x).is_eq(Ok(1)))
			|> List.sort_by_reversed(|x| distance(idx, x))
			|> List.get(0)?

	Ok((new_idx, freqs.set(idx, 0)?))
}

distance = |src, dest| if src > dest {
	6 - src + dest
} else {
	dest - src
}

precalculate_repetitions = |frequencies| {
	frequencies
		|> List.fold_try(
			(0, frequencies, 0),
			|(acc, freqs, idx), elem| {
			    if elem > 1 {
					Ok((acc + (elem - 1) * 6, freqs.set(idx, 1)?, idx + 1))
				} else {
					Ok((acc, freqs, idx + 1))
				}
			},
		)
}


to_positions = |input| {
	input
		|> Str.trim
		|> Str.to_utf8
		|> List.map_try(
			|character| {
				match character {
					'r' => Ok(0_.U64)
					'o' => Ok(1)
					'y' => Ok(2)
					'g' => Ok(3)
					'b' => Ok(4)
					'v' => Ok(5)
					_ => Err(UnsupportedCharacter)
				}
			},
		)
}

expect Day2.part1("obbvb").is_eq(Ok("16"))
expect Day2.part1("roygbv").is_eq(Ok("11"))
expect Day2.part1("vbgyor").is_eq(Ok("30"))
expect Day2.part1("vvvvvv").is_eq(Ok("35"))
expect Day2.part2("rybryb").is_eq(Ok("32"))
expect Day2.part2("vrvbvg").is_eq(Ok("33"))
