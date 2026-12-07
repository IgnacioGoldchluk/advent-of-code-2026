Day7 :: {}.{
	part1 = |input| {
		(x, y) = get_value("SHOVEL", parse(input)?)?

		Ok("${I64.to_str(x)},${I64.to_str(y)}")
	}

	part2 = |_input| Ok("2")
}

parse = |input| {
	input |> Str.trim |> Str.split_on("\n") |> List.map_try(to_op) |> Try.map_ok(Dict.from_list)
}

to_op = |coords| match coords {
	"${label} is at ${x},${y}" => Ok((label, Value((I64.from_str(x)?, I64.from_str(y)?))))
	"${label} is ${x},${y} from ${src}" => Ok((label, Distance((I64.from_str(x)?, I64.from_str(y)?), src)))
	"${label} is between ${p1} and ${p2}" => Ok((label, Between((p1, p2))))
	_ => Err(InvalidOperation)
}

get_value = |key, operations| match Dict.get(operations, key) {
	Ok(Value(val)) => Ok(val)
	Ok(Distance((x, y), src)) => {
		(src_x, src_y) = get_value(src, operations)?
		Ok((x + src_x, y + src_y))
	}
	Ok(Between((p1, p2))) => {
		(xp1, yp1) = get_value(p1, operations)?
		(xp2, yp2) = get_value(p2, operations)?

		Ok(((xp1 + xp2) // 2, (yp1 + yp2) // 2))
	}
	_ => Err(MissingKey)

}

expect {
	example = \\A is at 10606,13707
		\\B is +17,-161 from A
		\\C is -91,+60 from D
		\\E is at 10379,13888
		\\G is +0,-0 from H
		\\SHOVEL is between F and C
		\\F is at 9960,13817
		\\D is between E and B

	Day7.part1(example).is_eq(Ok("10185,13797"))
}
