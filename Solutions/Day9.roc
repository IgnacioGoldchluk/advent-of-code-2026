AllowedTiles : { up : List(U8), down : List(U8), left : List(U8), right : List(U8) }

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
	part2 = |_input| Ok("2")
}

build_grid : Str -> Dict((I128, I128), U8)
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

max_row_col = |grid| List.fold(Dict.keys(grid), (0.I128, 0.I128), |(max_r, max_c), (r, c)| (max_r.max(r), max_c.max(c)))

set_corners = |grid| {
	(max_row, max_col) = max_row_col(grid)

	grid
		|> Dict.insert((0, 0), 'F')
		|> Dict.insert((0, max_col), '7')
		|> Dict.insert((max_row, 0), 'L')
		|> Dict.insert((max_row, max_col), 'J')
}

us_to_print = |grid| Dict.fold(grid, 0, |acc, (row, col), tile| acc + base_print_us(tile) * (1 + row + 1000 * col))

base_print_us = |tile| match tile {
	'|' => 2
	'-' => 3
	'F' => 5
	'7' => 7
	'L' => 11
	'J' => 13
	_ => 0
}

get_valid = |grid, point, direction| {
	valids = Dict.get(allowed_tiles, Dict.get(grid, point) ?? '#') ?? empty_tiles

	match direction {
		Up => valids.down
		Down => valids.up
		Left => valids.right
		Right => valids.left
	}
}

set_knowns = |grid| {
	(changed, new_grid) =
		grid
			|> Dict.keep_if(|(_row_col, tile)| tile == '.')
			|> Dict.fold(
				(False, grid),
				|(changes, acc), (i, j), tile| {
					# Get the allowed tiles from the opposites
					up = get_valid(acc, (i - 1, j), Up)
					down = get_valid(acc, (i + 1, j), Down)
					left = get_valid(acc, (i, j - 1), Left)
					right = get_valid(acc, (i, j + 1), Right)

					overlap =
						[up, down, left, right]
							|> List.map(Set.from_list)
							|> List.fold(Set.from_list(all_tiles), Set.intersection)
							|> Set.to_list

					match overlap {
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

expect {
	example = \\...#..
		\\......
		\\F...F.
		\\L..7..
		\\......
		\\...#..

	Day9.part1(example) == Ok("290521")
}

# expect {
# 	example = \\...#..
# 		\\......
# 		\\F...F.
# 		\\L..7..
# 		\\......
# 		\\...#..
# 	Day9.part2(example) == Ok("662985")
# }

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

# expect {
# 	example = \\..........
# 		\\.|.F..|...
# 		\\..|....-..
# 		\\...L.F-..J
# 		\\L...#...-.
# 		\\.....-...|
# 		\\..7#L..|..
# 		\\|.........
# 		\\..||..-.-.
# 		\\..........
#
# 	Day9.part2(example) == Ok("2663193")
# }
