Position : (I128, I128)

Grid : Dict(Position, U8)

Day10 :: {}.{
	part1 = |input| {
		input
			|> Str.trim
			|> Str.split_on("\n\n")
			|> List.map(build_grid)
			|> List.map(min_instructions)
			|> List.fold(1, U64.times)
			|> U64.to_str
			|> Ok
	}
	part2 = |_input| Ok("2")
}

build_grid : Str -> Grid
build_grid = |input| {
	input
		|> Str.trim
		|> Str.split_on("\n")
		|> List.fold_with_index(
			Dict.empty(),
			|grid, row, i| {
				row
					|> Str.to_utf8
					|> List.fold_with_index(grid, |acc_grid, char, j| Dict.insert(acc_grid, (i.to_i128(), j.to_i128()), char))
			},
		)
}

neighbors : Position -> List(Position)
neighbors = |(i, j)| [(i - 1, j), (i + 1, j), (i, j + 1), (i, j - 1)]

distance_from_shelter : List((Position, U64)), Grid, Set(Position) -> U64
distance_from_shelter = |positions, grid, seen| match positions {
	[] => crash "No shelter found"
	[(pos, dist), .. as rest] => {
		if grid.get(pos) ?? '#' == 'S' {
			dist
		} else {
			candidates = pos
				|> neighbors
				|> List.keep_if(|p| grid.get(p) ?? '#' != '#' and !seen.contains(p))

			new_seen = Set.union(seen, Set.from_list(candidates))
			to_visit = List.map(candidates, |p| (p, dist + 1))
			distance_from_shelter(List.join([rest, to_visit]), grid, new_seen)
		}
	}
}

min_instructions : Grid -> U64
min_instructions = |grid| {
	grid
		|> Dict.keep_if(|(_, val)| val == '@')
		|> Dict.keys
		|> List.map(|robot| distance_from_shelter([(robot, 0)], grid, Set.single(robot)))
		|> List.sum
}

expect {
	example = \\###################
		\\#@#...#@....#@....#
		\\#.#.#.#.###.#.#####
		\\#...#.#.#.#.#.#...#
		\\#.#####.#.#.#.#.#.#
		\\#....S#...#S#...#S#
		\\###################
		\\
		\\#########################
		\\#@..#.#@....#@..#.#@....#
		\\#.###.#.#####.#.#.#####.#
		\\#.....#.#...#.#.#.#.#...#
		\\#####.#.#.###.###.#.#.###
		\\#....S#....S#....S#....S#
		\\#########################
		\\
		\\#########################
		\\#@..#...#@....#.#@......#
		\\#.#.#.#.#.#####.#.#.#####
		\\#.#...#.#.#.....#.#.....#
		\\#.#######.#.###.#.#####.#
		\\#...#...#.#...#.#.#...#.#
		\\#.#.#.###.###.#.#.###.#.#
		\\#.#....S#.....#S#...#..S#
		\\#########################

	Day10.part1(example) == Ok("48384")
}
