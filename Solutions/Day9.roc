AllowedTiles : { up : List(U8), down : List(U8), left : List(U8), right : List(U8) }

Point : (I128, I128)

Grid : Dict((I128, I128), U8)

Direction : [Up, Down, Left, Right]

all_tiles = ['-', '|', 'F', 'L', '7', 'J']

# Unreachable but I don't want to deal with errors
empty_tiles = { up: [], down: [], left: [], right: [] }

allowed_tiles : Dict(U8, AllowedTiles)
allowed_tiles = Dict.from_list([
	('F', { up: ['-', 'L', 'J'], left: ['|', '7', 'J'], right: ['-', '7', 'J'], down: ['|', 'J', 'L'] }),
	('-', { up: ['L', 'J', '-'], left: ['-', 'F', 'L'], right: ['-', '7', 'J'], down: ['F', '7', '-'] }),
	('|', { up: ['|', 'F', '7'], left: ['|', '7', 'J'], right: ['|', 'F', 'L'], down: ['|', 'L', 'J'] }),
	('J', { up: ['|', 'F', '7'], left: ['-', 'L', 'F'], right: ['|', 'F', 'L'], down: ['-', 'F', '7'] }),
	('L', { up: ['|', 'F', '7'], left: ['|', '7', 'J'], right: ['-', '7', 'J'], down: ['-', 'F', '7'] }),
	('7', { up: ['-', 'J', 'L'], left: ['-', 'F', 'L'], right: ['F', 'L', '|'], down: ['|', 'L', 'J'] }),
	('.', { up: all_tiles, left: all_tiles, right: all_tiles, down: all_tiles }),
	('#', { up: ['L', 'J', '-'], left: ['|', 'J', '7'], right: ['F', '|', 'L'], down: ['-', 'F', '7'] }),
])

Day9 :: {}.{
	part1 = |input| {
		input
			|> build_grid
			|> set_corners
			|> set_knowns
			|> us_to_print
			|> I128.to_str
			|> Ok
	}
	part2 = |input| {
		solution = input
			|> build_grid
			|> set_corners
			|> set_knowns
			|> solve

		us_to_print(solution.ok_or(Dict.empty())) |> I128.to_str |> Ok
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

max_row_col : Grid -> Point
max_row_col = |grid| List.fold(Dict.keys(grid), (0.I128, 0.I128), |(max_r, max_c), (r, c)| (max_r.max(r), max_c.max(c)))

set_corners : Grid -> Grid
set_corners = |grid| {
	(max_row, max_col) = max_row_col(grid)

	grid
		|> Dict.insert((0, 0), 'F')
		|> Dict.insert((0, max_col), '7')
		|> Dict.insert((max_row, 0), 'L')
		|> Dict.insert((max_row, max_col), 'J')
}

us_to_print : Grid -> I128
us_to_print = |grid| Dict.fold(grid, 0, |acc, (row, col), tile| acc + base_print_us(tile) * (1 + row + 1000 * col))

base_print_us : U8 -> I128
base_print_us = |tile| match tile {
	'|' => 2
	'-' => 3
	'F' => 5
	'7' => 7
	'L' => 11
	'J' => 13
	_ => 0
}

get_valid : Grid, Point, Direction -> List(U8)
get_valid = |grid, point, direction| {
	valids = Dict.get(allowed_tiles, Dict.get(grid, point) ?? '#') ?? empty_tiles

	match direction {
		Up => valids.down
		Down => valids.up
		Left => valids.right
		Right => valids.left
	}
}

possible_tiles : Grid, Point -> List(U8)
possible_tiles = |grid, (i, j)| {
	# Get the allowed tiles from the opposites
	up = get_valid(grid, (i - 1, j), Up)
	down = get_valid(grid, (i + 1, j), Down)
	left = get_valid(grid, (i, j - 1), Left)
	right = get_valid(grid, (i, j + 1), Right)

	[up, down, left, right]
		|> List.map(Set.from_list)
		|> List.fold(Set.from_list(all_tiles), Set.intersection)
		|> Set.to_list
}

set_knowns : Grid -> Grid
set_knowns = |grid| {
	(changed, new_grid) =
		grid
			|> Dict.keep_if(|(_row_col, tile)| tile == '.')
			|> Dict.fold(
				(False, grid),
				|(changes, acc), (i, j), tile| {
					match possible_tiles(acc, (i, j)) {
						[value] => (True, Dict.insert(acc, (i, j), value))
						_ => (changes, Dict.insert(acc, (i, j), tile))
					}
				},
			)

	if changed {
		set_knowns(new_grid)
	} else {
		new_grid
	}
}

new_direction : Direction, U8 -> Direction
new_direction = |direction, tile| match (direction, tile) {
	(Up, 'F') => Right
	(Left, 'F') => Down
	(Up, '|') => Up
	(Down, '|') => Down
	(Left, '-') => Left
	(Right, '-') => Right
	(Down, 'L') => Right
	(Left, 'L') => Up
	(Down, 'J') => Left
	(Right, 'J') => Up
	(Right, '7') => Down
	(Up, '7') => Left
	_ => crash "Unreachable direction tile pair: ${Str.inspect(direction)} ${tile.to_str()}"
}

do_valid_circuit : Grid, Point, Direction, Set(Point), U64 -> Bool
do_valid_circuit = |grid, (i, j), direction, seen, path_length| {
	new_pos = match direction {
		Up => (i - 1, j)
		Down => (i + 1, j)
		Left => (i, j - 1)
		Right => (i, j + 1)
	}

	if Set.contains(seen, new_pos) {
		seen.len() == path_length
	} else {
		tile = Dict.get(grid, new_pos) ?? crash "Unreachable new position: ${Str.inspect((i, j))}"
		if tile == '.' {
			True
		} else
			do_valid_circuit(grid, new_pos, new_direction(direction, tile), Set.insert(seen, new_pos), path_length)
	}
}

valid_circuit : Grid, Point, U8, U64 -> Bool
valid_circuit = |grid, position, tile, path_length| {
	# Each tile has 2 possible directions to branch to. We can pick one at random and
	# traverse until we hit a seen position or if we hit an unseen tile. If the set
	# length when hitting a seen position is < path_length the circuit is invalid
	direction = match tile {
		'F' => Down
		'J' => Left
		'L' => Right
		'7' => Down
		'-' => Right
		'|' => Down
		_ => crash "Unreachable tile"
	}

	do_valid_circuit(grid, position, direction, Set.single(position), path_length)
}

solve : Grid -> Try(Grid, _)
solve = |grid| {
	path_length = Dict.values(grid) |> List.count_if(|tile| tile != '#')
	damaged = Dict.keep_if(grid, |(_coords, val)| val == '.') |> Dict.keys
	do_solve(grid, damaged, path_length)
}

try_candidates : List(U8), Grid, Point, List(Point), U64 -> Try(Grid, _)
try_candidates = |tiles, grid, position, damaged, path_length| {
	match tiles {
		[] => Err(InvalidSolution)
		[tile, .. as rest_tiles] => {
			new_grid = Dict.insert(grid, position, tile)

			if valid_circuit(new_grid, position, tile, path_length) {
				match do_solve(new_grid, damaged, path_length) {
					Ok(solution) => Ok(solution)
					Err(_) => try_candidates(rest_tiles, grid, position, damaged, path_length)
				}
			} else {
				try_candidates(rest_tiles, grid, position, damaged, path_length)
			}
		}
	}
}

do_solve : Grid, List(Point), U64 -> Try(Grid, [InvalidSolution])
do_solve = |grid, damaged, path_length| {
	match damaged {
		[] => Ok(grid)
		[position, .. as rest_damaged] => {
			possible_tiles(grid, position)
				|> try_candidates(grid, position, rest_damaged, path_length)
		}
	}
}

expect {
	example = \\...#..
		\\......
		\\F...F.
		\\L..7..
		\\......
		\\...#..

	Day9.part1(example) == Ok("290521")
}

expect {
	example = \\...#..
		\\......
		\\F...F.
		\\L..7..
		\\......
		\\...#..
	Day9.part2(example) == Ok("662985")
}

expect {
	example = \\F-7
		\\|#|
		\\L-J

	Day9.part1(example) == Ok("50104")
}

expect {
	example = \\..........
		\\.|.F..|...
		\\..|....-..
		\\...L.F-..J
		\\L...#...-.
		\\.....-...|
		\\..7#L..|..
		\\|.........
		\\..||..-.-.
		\\..........

	Day9.part1(example) == Ok("1853455")
}

expect {
	example = \\..........
		\\.|.F..|...
		\\..|....-..
		\\...L.F-..J
		\\L...#...-.
		\\.....-...|
		\\..7#L..|..
		\\|.........
		\\..||..-.-.
		\\..........

	Day9.part2(example) == Ok("2663193")
}
