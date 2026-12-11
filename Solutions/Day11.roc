Day11 :: {}.{
	part1 = |input| {
		value = input |> Str.trim |> Str.split_on("\n") |> List.fold_try(2026, apply_instruction)
		value? |> I128.to_str |> Ok
	}
	part2 = |_input| Ok("2")
}

apply_instruction : I128, Str -> Try(I128, _)
apply_instruction = |acc, instruction| match instruction {
	"acc = ${num} - acc if acc < ${cmp}" => {
		if acc < I128.from_str(cmp)? {
			Ok(I128.from_str(num)? - acc)
		} else {
			Ok(acc)
		}
	}
	"acc = ${num} - acc if acc > ${cmp}" => {
		if acc > I128.from_str(cmp)? {
			Ok(I128.from_str(num)? - acc)
		} else {
			Ok(acc)
		}
	}
	"acc = acc + ${num} if acc > ${cmp}" => {
		if acc > I128.from_str(cmp)? {
			Ok(acc + I128.from_str(num)?)
		} else {
			Ok(acc)
		}
	}
	"acc = acc + ${num} if acc < ${cmp}" => {
		if acc < I128.from_str(cmp)? {
			Ok(acc + I128.from_str(num)?)
		} else {
			Ok(acc)
		}
	}
	"acc = acc + ${num}" => Ok(acc + I128.from_str(num)?)
	"acc = ${num} - acc" => Ok(I128.from_str(num)? - acc)
	e => crash e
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
