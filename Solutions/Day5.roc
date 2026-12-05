Day5 :: {}.{
	part1 = |input| {
		commands = input |> Str.trim |> Str.split_on(" ") |> List.map_try(parse_button)?

		results =
			List.fold_try(
				commands,
				Set.empty(),
				|acc, cmd| {
					List.fold_try(
						commands,
						acc,
						|acc2, cmd2| {
							List.fold_try(commands, acc2, |acc3, cmd3| Ok(Set.insert(acc3, apply_commands(0, [cmd, cmd2, cmd3])?)))
						},
					)
				},
			)?

		results |> Set.to_list |> List.sum |> U64.to_str |> Ok
	}
	part2 = |input| {
		commands = input |> Str.trim |> Str.split_on(" ") |> List.map_try(parse_button)?
		values = collect_all(commands, Set.single(0), Set.single(0))?
		values |> Set.to_list |> List.sum |> U64.to_str |> Ok
	}
}

collect_all = |commands, existing_numbers, new_numbers| {
	if Set.is_empty(new_numbers) {
		Ok(existing_numbers)
	} else {
		new_unseen = List.fold_try(
			commands,
			Set.empty(),
			|acc, cmd| {
				Set.to_list(new_numbers).fold_try(
					acc,
					|acc2, number| {
						value = apply_command(number, cmd)?
						if existing_numbers.contains(value) or value > 9_999 {
							Ok(acc2)
						} else {
							Ok(Set.insert(acc2, value))
						}
					},

				)
			},
		)?

		collect_all(commands, Set.union(existing_numbers, new_unseen), new_unseen)
	}
}

apply_commands = |starting_value, commands| List.fold_try(commands, starting_value, apply_command)

apply_command = |value, command| {
	match command {
		Append(digit) => Ok(value * 10 + digit)
		Multiply(digit) => Ok(value * digit)
		Divide(digit) => Ok(value // digit)
		Replace((src, dest)) =>
			value
				|> U64.to_str
				|> Str.replace_each(U64.to_str(src), U64.to_str(dest))
				|> U64.from_str
		ToOctal => Ok(to_octal(value))
		Bksp => Ok(value // 10)

	}
}

to_digit = |char| U8.to_u64(char - '0')

parse_button = |input| {
	match Str.to_utf8(input) {
		['[', digit, ']'] => Ok(Append(to_digit(digit)))
		['[', '*', digit, ']'] => Ok(Multiply(to_digit(digit)))
		['[', '/', digit, ']'] => Ok(Divide(to_digit(digit)))
		['[', d1, '-', '>', d2, ']'] => Ok(Replace((to_digit(d1), to_digit(d2))))
		['[', 'o', 'c', 't', ']'] => Ok(ToOctal)
		['[', 'b', 'k', 's', 'p', ']'] => Ok(Bksp)
		_ => Err(UnknownCommand)
	}
}

to_octal = |n| do_octal(n, 1, 0)

do_octal = |n, pos, res| if n == 0 {
	res
} else {
	do_octal(n // 8, pos * 10, res + (n % 8) * pos)
}

example = "[9] [*9] [/2] [1->9] [oct] [bksp]"
expect Day5.part1(example).is_eq(Ok("4268"))
expect Day5.part2(example).is_eq(Ok("35332647"))
