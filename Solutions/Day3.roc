Day3 :: {}.{
	part1 = |input| {
		trees = tree_positions(input)
		trees_set = Set.from_list(trees)

		(total, _) =
			trees
				|> List.fold(
					(0, 0),
					|(acc, idx), tree_pos| {
						(r, c) = tree_pos

						new_squares =
							trees
								|> List.sublist({ start: idx + 1, len: trees.len() })
								|> List.keep_while(|(new_r, _)| new_r == r)
								|> List.count_if(
									|(_, new_col)| {
										d = new_col - c
										trees_set.contains((r + d, c)) and trees_set.contains((r + d, c + d))
									},
								)

						(acc + new_squares, idx + 1)
					},
				)

		Ok(U64.to_str(total))
	}

	part2 = |input| {
		trees = tree_positions(input)
		trees_set = Set.from_list(trees)

		(total, _) =
			trees
				|> List.fold(
					(0, 0),
					|(acc, idx), tree_pos| {
						(r, c) = tree_pos

						new_squares =
							trees
								|> List.sublist({ start: idx + 1, len: trees.len() })
								|> List.keep_if(|(new_r, new_c)| new_r >= r and new_c > c)
								|> List.count_if(
									|(new_r, new_c)| {
										dr = new_r - r
										dc = new_c - c
										c >= dr and trees_set.contains((r + dc, c - dr)) and new_c >= dr and trees_set.contains((new_r + dc, new_c - dr))
									},
								)

						(acc + new_squares, idx + 1)
					},
				)

		Ok(U64.to_str(total))
	}
}

tree_positions = |input| {
	input
		|> Str.trim
		|> Str.split_on("\n")
		|> List.map_with_index(
			|line, row| {
				line
					|> Str.to_utf8
					|> List.map_with_index(|chr, col| ((row, col), chr))
			},
		)
		|> List.join
		|> List.keep_if(|((_, _), chr)| chr == '#')
		|> List.map(|(row_col, _chr)| row_col)
}

forest1 = \\#...#
	\\.....
	\\.....
	\\.....
	\\#...#

forest2 = \\#####
	\\#####
	\\#####
	\\#####
	\\#####

forest3 = \\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#

forest4 = \\.#...
	\\....#
	\\.....
	\\#....
	\\...#.

forest5 = \\#######
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
expect Day3.part1(forest1).is_eq(Ok("1"))
expect Day3.part1(forest2).is_eq(Ok("30"))
expect Day3.part2(forest3).is_eq(Ok("5"))
expect Day3.part2(forest5).is_eq(Ok("196"))
expect Day3.part2(forest4).is_eq(Ok("1"))
