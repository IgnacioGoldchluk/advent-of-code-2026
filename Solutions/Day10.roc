Position : (I128, I128)

Grid : Dict(Position, U8)

BotGroup : List(Position)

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
	part2 = |input| {
		input
			|> Str.trim
			|> Str.split_on("\n\n")
			|> List.map(build_grid)
			|> List.map(min_instructions_broadcast)
			|> List.fold(1, U64.times)
			|> U64.to_str
			|> Ok
	}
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

directions = [(1, 0), (-1, 0), (0, 1), (0, -1)]

neighbors : Position, Grid -> List(Position)
neighbors = |(i, j), grid| {
	List.map(
		directions,
		|(di, dj)| {
			new_p = (i + di, j + dj)
			if (grid.get(new_p) ?? '#' != '#') new_p else (i, j)
		},
	)
}

get_distances : List(Position), Dict(Position, U64), Grid -> Dict(Position, U64)
get_distances = |to_visit, distances, grid| match to_visit {
	[] => distances
	[point, .. as rest] => {
		(new_to_visit, new_distances) =
			point
				|> neighbors(grid)
				|> List.fold(
					(rest, distances),
					|(tv, d), p| {
						if d.contains(p) {
							(tv, d)
						} else {
							prev_dist = d.get(point) ?? crash "Invalid point"
							(List.append(tv, p), Dict.insert(d, p, prev_dist + 1))
						}
					},
				)

		get_distances(new_to_visit, new_distances, grid)
	}
}

min_instructions : Grid -> U64
min_instructions = |grid| {
	robots = Dict.keep_if(grid, |(_, val)| val == '@') |> Dict.keys
	shelters = Dict.keep_if(grid, |(_, val)| val == 'S') |> Dict.keys

	initial = shelters |> List.map(|s| (s, 0)) |> Dict.from_list

	distances = get_distances(shelters, initial, grid)

	robots
		|> List.map(|robot_pos| Dict.get(distances, robot_pos) ?? crash "Unreachable")
		|> List.sum
}

find_new_min = |start_min, to_visit| {
	# Next distanc >= start_min in the buckets that contains positions to traverse
	var $new_min = start_min
	while (Dict.get(to_visit, $new_min) ?? []) |> List.is_empty {
		$new_min = $new_min + 1
	}
	$new_min
}

pop_first = |l| match l {
	Ok([_first, .. as rest]) => Ok(rest)
	_ => Err(Missing)
}

prepend = |list, value| match list {
	Ok(l) => Ok(List.prepend(l, value))
	_ => Ok([value])
}

a_star : U64, Set(BotGroup), Dict(U64, List(BotGroup)), (BotGroup -> U64), Dict(Position, List(Position)), BotGroup -> U64
a_star = |min_possible, seen, to_visit, max_distance, moves, robots| {
	if max_distance(robots) == 0 {
		min_possible
	} else {
		new_min = find_new_min(min_possible, to_visit)
		new_robots = (Dict.get(to_visit, new_min) ?? []) |> List.first ?? crash "Unreachable"
		new_to_visit = Dict.update(to_visit, new_min, pop_first)

		if seen.contains(new_robots) {
			a_star(new_min, seen, new_to_visit, max_distance, moves, new_robots)
		} else {
			new_seen = Set.insert(seen, new_robots)
			g = new_min - max_distance(new_robots) + 1
			final_todo = List.fold(
				[0, 1, 2, 3],
				new_to_visit,
				|tv, idx| {
					next = List.map_try(new_robots, |p| (moves.get(p) ?? []) |> List.get(idx)) ?? crash "Unreachable"

					if new_seen.contains(next) {
						tv
					} else {
						Dict.update(tv, g + max_distance(next), |rp| prepend(rp, next))
					}
				},
			)
			a_star(new_min, new_seen, final_todo, max_distance, moves, new_robots)
		}
	}
}

min_instructions_broadcast : Grid -> U64
min_instructions_broadcast = |grid| {
	valid_positions = Dict.keep_if(grid, |(_pos, v)| v != '#')
	moves = Dict.map(valid_positions, |p, _| neighbors(p, grid))
	robots = valid_positions |> Dict.keep_if(|(_, v)| v == '@') |> Dict.keys
	shelters = Dict.keep_if(valid_positions, |(_, val)| val == 'S') |> Dict.keys
	initial = shelters |> List.map(|s| (s, 0)) |> Dict.from_list

	distances = get_distances(shelters, initial, grid)

	max_distance = |ps| List.map(ps, |p| Dict.get(distances, p) ?? U64.highest) |> List.max ?? U64.highest

	min_possible = max_distance(robots)
	to_visit = Dict.single(min_possible, [robots])
	a_star(min_possible, Set.empty(), to_visit, max_distance, moves, robots)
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

	Day10.part2(example) == Ok("11424")
}
