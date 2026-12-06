Day6 :: {}.{
	part1 = |input| {
		grid = build_grid(input)?

		edge_distances = grid |> edges |> List.map(|edge| distances(edge, grid))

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

	find_coords = |input, id1, id2, id3, target_id| {
		grid = build_grid(input)?

		grid_edges = edges(grid)
		origin = List.get(grid_edges, 0)?
		origin_dists = distances(origin, grid)

		local_coords = build_local_coords(grid, grid_edges, origin_dists)?

		# Once we have the function to convert from distance to local coordinates,
		# get the coordinates for ids 1, 2, 3 and target. We have to find the transformation
		# function that gets all the points aligned. There are 8 possible transformation functions,
		# there are 4 functions to mirror coordinates, and we also have to consider that the
		# (x,y) may also be (y,x). Try all of them until one is aligned with all the coordinates
		coords_1 = local_coords(1)?
		coords_2 = local_coords(2)?
		coords_3 = local_coords(3)?
		coords_target = local_coords(target_id)?

		((x1, y1), (x2, y2), (x3, y3)) = (id1, id2, id3)

		transforms = [
			|(x, y)| (x, y),
			|(x, y)| (-x, y),
			|(x, y)| (x, -y),
			|(x, y)| (-x, -y),
			|(x, y)| (y, x),
			|(x, y)| (-y, x),
			|(x, y)| (y, -x),
			|(x, y)| (-y, -x),
		]

		transformation =
			List.find_first(
				transforms,
				|transform| {
					(px1, py1) = transform(coords_1)
					(px2, py2) = transform(coords_2)
					(px3, py3) = transform(coords_3)
					ox = x1 - px1
					oy = y1 - py1
					px2 + ox == x2 and py2 + oy == y2 and px3 + ox == x3 and py3 + oy == y3
				},
			)?

		(px1, py1) = transformation(coords_1)
		ox = x1 - px1
		oy = y1 - py1
		(pxt, pyt) = transformation(coords_target)

		Ok("${I64.to_str(pxt + ox)},${I64.to_str(pyt + oy)}")
	}

	part2 = |input| find_coords(input, (47, 30), (29, 59), (56, 35), 2026)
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

## Convert from node to (x,y) position
build_local_coords = |grid, grid_edges, distances_from_origin| {
	# Manhattan distance between p0 and p1 = |xp1 - xp0| + |yp1 - yp0|
	# Pick a random edge (p0) as (0, 0) = (x0, y0)
	# Manhattan distance to center is |x - 0| + |y - 0| = x + y
	# Get the 2 edges on the same row and column. Doesn't matter which. The point is that those
	# edges have the same distance to the origin, we take them as cx (edge on same row) and
	# cy (edge on same column) and discard the opposite edge
	# Manhattan distance of cx and cy to any point p1 is
	# to cx -> |max_x - xp1| + |yp1 - 0| = max_x - xp1 + yp1
	# to cy -> |xp1 - 0| + |max_y - yp1| = xp1 + max_y - yp1
	# So we have d0 = x + y; dcx = max_x - x + y; dcy = x + max_y - y
	# Doing algebra we get x = (d0 + max_x - dcx) // 2; y = (d0 + max_y - dcy) // 2
	(cx, cy) = match List.sort_by(grid_edges, |c| Dict.get(distances_from_origin, c).ok_or(0)) {
		[_, c1, c2, _] => Ok((c1, c2))
		_ => Err(InvalidGrid)
	}?

	cx_dists = distances(cx, grid)
	cy_dists = distances(cy, grid)
	max_x = Dict.get(distances_from_origin, cx)?
	max_y = Dict.get(distances_from_origin, cy)?

	local_coords = |node| {
		d0 = Dict.get(distances_from_origin, node)?
		dcx = Dict.get(cx_dists, node)?
		dcy = Dict.get(cy_dists, node)?

		Ok(((d0 + max_x - dcx) // 2, (d0 + max_y - dcy) // 2))
	}

	Ok(local_coords)
}

example = \\7-8
	\\6-9,8
	\\1-4,6
	\\5-7,6,2
	\\9-2,4
	\\3-1
	\\8-3

expect Day6.part1(example).is_eq(Ok("6"))
expect Day6.find_coords(example, (11, 20), (10, 22), (12, 20), 7).is_eq(Ok("12,22"))
