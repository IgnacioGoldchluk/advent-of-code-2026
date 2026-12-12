Day11 :: {}.{
	part1 = |input| {
		value = input |> Str.trim |> Str.split_on("\n") |> List.fold_try(2026, apply_instruction)
		value? |> I128.to_str |> Ok
	}
	part2 = |input| {
		input
			|> Str.trim
			|> Str.split_on("\n")
			|> List.rev
			|> List.fold([(2026, 2026)], apply_reverse_instruction)
			|> List.map(|(lhs, rhs)| rhs - lhs + 1)
			|> List.sum
			|> I128.to_str
			|> Ok
	}
}

to_int = |num| I128.from_str(num) ?? crash "Invalid number: ${num}"

cond_range = |condition| match condition {
	"acc > ${num}" => (to_int(num) + 1, I128.highest)
	"acc < ${num}" => (I128.lowest, to_int(num) - 1)
	e => crash "Invalid condition: ${e}"
}

not_cond_range = |condition| match condition {
	"acc > ${num}" => (I128.lowest, to_int(num))
	"acc < ${num}" => (to_int(num), I128.highest)
	e => crash "Invalid condition: ${e}"
}

transformation = |operation| match operation {
	"acc = acc + ${num}" => {
		n = to_int(num)
		|(lhs, rhs)| (lhs - n, rhs - n)
	}
	"acc = ${num} - acc" => {
		n = to_int(num)
		|(lhs, rhs)| (n - rhs, n - lhs)
	}
	e => crash "Invalid operation: ${e}"
}

range_order = |(this_min, this_max), (other_min, other_max)| {
	match this_min.order_relative_to(other_min) {
		Same => this_max.order_relative_to(other_max)
		other => other
	}
}

merge = |ranges| {
	sorted_ranges = List.sort_with(ranges, range_order)
	first = List.first(sorted_ranges) ?? crash "Empty ranges"

	(merged_ranges, _) =
		List.fold(
			sorted_ranges,
			([first], 0),
			|(acc, last_idx), (lhs, rhs)| {
				(last_min, last_max) = List.last(acc) ?? crash "Empty ranges"
				if lhs <= last_max + 1 {
					new_acc = List.set(acc, last_idx, (last_min, last_max.max(rhs))) ?? crash "Out of bounds"
					(new_acc, last_idx)
				} else {
					new_last = (lhs, rhs)
					(List.append(acc, new_last), last_idx + 1)
				}
			},
		)

	merged_ranges
}

intersection = |ranges, (min, max)| {
	ranges
		|> List.keep_if(|(lhs, rhs)| lhs <= max and rhs >= min)
		|> List.map(|(lhs, rhs)| (lhs.max(min), rhs.min(max)))
}

apply_reverse_instruction = |ranges, instruction| {
	(operation, condition) = match Str.split_on(instruction, " if ") {
		[op] => (op, "")
		[op, cond] => (op, cond)
		_ => crash "Invalid instruction: ${instruction}"
	}

	new_ranges = List.map(ranges, transformation(operation))

	match condition {
		"" => new_ranges
		cond => {
			List.join([intersection(new_ranges, cond_range(cond)), intersection(ranges, not_cond_range(cond))])
		}
	}
		|> merge
}

matches_condition = |acc, cond| match cond {
	"acc < ${cmp}" => acc < to_int(cmp)
	"acc > ${cmp}" => acc > to_int(cmp)
	e => crash "Invalid condition: ${e}"
}

apply_instruction : I128, Str -> Try(I128, _)
apply_instruction = |acc, instruction| match instruction {
	"acc = ${num} - acc if ${cond}" => {
		if (matches_condition(acc, cond)) Ok(I128.from_str(num)? - acc) else Ok(acc)
	}
	"acc = ${num} - acc if ${cond}" => {
		if (matches_condition(acc, cond)) Ok(I128.from_str(num)? - acc) else Ok(acc)
	}
	"acc = acc + ${num} if ${cond}" => {
		if (matches_condition(acc, cond)) Ok(acc + I128.from_str(num)?) else Ok(acc)
	}
	"acc = acc + ${num} if ${cond}" => {
		if (matches_condition(acc, cond)) Ok(acc + I128.from_str(num)?) else Ok(acc)
	}
	"acc = acc + ${num}" => Ok(acc + I128.from_str(num)?)
	"acc = ${num} - acc" => Ok(I128.from_str(num)? - acc)
	e => crash "Invalid instruction: ${e}"
}

expect {
	example = \\acc = acc + 48 if acc < 460
		\\acc = 1538 - acc
		\\acc = 2109 - acc if acc > 1055
		\\acc = acc + 513
		\\acc = acc + -8 if acc > 1554
		\\acc = 3937 - acc
		\\acc = 4773 - acc if acc > 2385
		\\acc = acc + 1 if acc > 2380
		\\acc = 4765 - acc if acc < 2382
		\\acc = acc + -1 if acc < 2384
		\\acc = 4769 - acc if acc < 2385
		\\acc = acc + -359

	Day11.part1(example) == Ok("3545")
}

expect {
	example = \\acc = acc + 48 if acc < 460
		\\acc = 1538 - acc
		\\acc = 2109 - acc if acc > 1055
		\\acc = acc + 513
		\\acc = acc + -8 if acc > 1554
		\\acc = 3937 - acc
		\\acc = 4773 - acc if acc > 2385
		\\acc = acc + 1 if acc > 2380
		\\acc = 4765 - acc if acc < 2382
		\\acc = acc + -1 if acc < 2384
		\\acc = 4769 - acc if acc < 2385
		\\acc = acc + -359

	Day11.part2(example) == Ok("40")
}
