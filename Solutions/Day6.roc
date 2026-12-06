Day6 :: {}.{
	part1 = |input| {
		grid = build_grid(input)?

		edge_distances =
			grid
				|> edges
				|> List.map(|edge| distances(edge, grid))

		center =
			grid
				|> Dict.keys
				|> List.find_first(
					|node| {
						List.map(
							edge_distances,
							|dists| {
								Dict.get(dists, node).ok_or(0)
							},
						)
							|> Set.from_list
							|> Set.len == 1
					},
				)?

		Ok(center |> U64.to_str)
	}
	part2 = |_input| Ok("2")
}

build_grid = |input| {
	input
		|> Str.trim
		|> Str.split_on("\n")
		|> List.fold_try(
			Dict.empty(),
			|acc, line| {
				connections = build_connections(line)?

				List.fold(
					connections,
					acc,
					|conns, (node1, node2)| {
						conns
							|> add_connection(node1, node2)
							|> add_connection(node2, node1)
					},
				)
					|> Ok
			},
		)
}

add_connection = |connections, src, dest| {
	Dict.update(
		connections,
		src,
		|value| match value {
			Ok(existing) => Ok(List.append(existing, dest))
			Err(_) => Ok(List.single(dest))
		},
	)
}

build_connections = |line| {
	match line {
		"${num}-${connections}" => {
			node = U64.from_str(num)?

			connections
				|> Str.split_on(",")
				|> List.map_try(|conn| Ok((node, U64.from_str(conn)?)))
		}
		_ => Err(InvalidConnection)
	}
}

edges = |grid| {
	grid
		|> Dict.to_list
		|> List.keep_if(|(_node, cons)| List.len(cons) == 2)
		|> List.map(|(node, _)| node)
}

distances = |start, grid| bfs(grid, Dict.single(start, 0), [start], 1)

# Done by AntiGravity because I didn't feel like coding BFS by hand
bfs = |grid, dists, frontier, dist| {
	if List.is_empty(frontier) {
		dists
	} else {
		(next_dists, next_frontier) =
			List.fold(
				frontier,
				(dists, []),
				|(acc_dists, acc_frontier), node| {
					List.fold(
						Dict.get(grid, node).ok_or([]),
						(acc_dists, acc_frontier),
						|(d, f), neighbor| {
							if Dict.contains(d, neighbor) {
								(d, f)
							} else {
								(Dict.insert(d, neighbor, dist), List.append(f, neighbor))
							}
						},
					)
				},
			)

		bfs(grid, next_dists, next_frontier, dist + 1)
	}
}

example = \\7-8
	\\6-9,8
	\\1-4,6
	\\5-7,6,2
	\\9-2,4
	\\3-1
	\\8-3

expect Day6.part1(example).is_eq(Ok("6"))
