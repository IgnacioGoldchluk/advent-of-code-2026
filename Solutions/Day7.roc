# Luckily this is in Roc's documentation :D
Rational :: { num : I128, den : I128 }.{
	new : I128, I128 -> Rational
	new = |num, den| {
		if num == 0 {
			{ num: 0, den: 1 }
		} else {
			# Represent as irreductible with sign in the numerator
			sign = if den < 0 {
				-1
			} else {
				1
			}
			n = num * sign
			d = den * sign
			g = gcd_neg(n, d)
			{ num: n // g, den: d // g }
		}
	}

	plus : Rational, Rational -> Rational
	plus = |{ num: a_num, den: a_den }, { num: b_num, den: b_den }| {
		g = gcd_neg(a_den, b_den)
		da = a_den // g
		db = b_den // g
		new(a_num * db + b_num * da, a_den * db)
	}

	negate : Rational -> Rational
	negate = |{ num: num, den: den }| new(num * -1, den)

	minus : Rational, Rational -> Rational
	minus = |a, b| a + b.negate()

	div_by : Rational, Rational -> Rational
	div_by = |{ num: a_num, den: a_den }, { num: b_num, den: b_den }| new(a_num * b_den, a_den * b_num)

	is_eq : Rational, Rational -> Bool
	is_eq = |a, b| a.num == b.num and a.den == b.den

	times : Rational, Rational -> Rational
	times = |{ num: a_num, den: a_den }, { num: b_num, den: b_den }| new(a_num * b_num, a_den * b_den)

	to_str : Rational -> Str
	to_str = |{ num: n, den: d }| {
		if d == 1 {
			I128.to_str(n)
		} else {
			"${I128.to_str(n)}/${I128.to_str(d)}"
		}
	}
}

Equation := { coeffs : Dict(Str, Rational), rx : Rational, ry : Rational }

zero = Rational.new(0, 1)

one = Rational.new(1, 1)

minus_one = Rational.new(-1, 1)

Day7 :: {}.{
	part1 = |input| solve(input, "SHOVEL")
	part2 = |input| solve(input, "X")
}

gcd_neg = |a, b| if a < 0 or b < 0 {
	gcd(a.abs(), b.abs())
} else {
	gcd(a, b)
}

gcd = |a, b| if b == 0 {
	a
} else {
	gcd(b, a % b)
}

add_coeff = |coeffs, key, delta| {
	if delta == zero {
		coeffs
	} else {
		updated = match Dict.get(coeffs, key) {
			Ok(cur) => cur + delta
			Err(_) => delta
		}
		if updated == zero {
			Dict.remove(coeffs, key)
		} else {
			Dict.insert(coeffs, key, updated)
		}
	}
}

pop_shortest_row = |rows| {
	first = List.get(rows, 0)?
	(_, best_idx, _) = List.fold(
		rows,
		(Dict.len(first.coeffs), 0, 0),
		|(best_len, best_i, idx), row| {
			len = Dict.len(row.coeffs)
			if len < best_len {
				(len, idx, idx + 1)
			} else {
				(best_len, best_i, idx + 1)
			}
		},
	)
	pivot = List.get(rows, best_idx)?
	rest = List.drop_at(rows, best_idx)
	Ok((pivot, rest))
}

solve_target = |target, rows| {
	(pivot, rest) = pop_shortest_row(List.keep_if(rows, |r| Dict.len(r.coeffs) > 0))?
	entries = Dict.to_list(pivot.coeffs)
	match entries {
		[(name, coeff)] if name == target => {
			Ok((pivot.rx / coeff, pivot.ry / coeff))
		}
		_ => {
			(piv_var, piv_coeff) = List.find_first(entries, |(k, _)| k != target)?
			piv_others = List.keep_if(entries, |(k, _)| k != piv_var)
			next_rows = List.map(
				rest,
				|row| {
					match Dict.get(row.coeffs, piv_var) {
						Err(_) => row
						Ok(c) => {
							factor = c / piv_coeff
							base_coeffs = Dict.remove(row.coeffs, piv_var)
							new_coeffs = List.fold(
								piv_others,
								base_coeffs,
								|acc, (k, v)| add_coeff(acc, k, -(factor * v)),
							)
							new_rx = row.rx - factor * pivot.rx
							new_ry = row.ry - factor * pivot.ry
							{ coeffs: new_coeffs, rx: new_rx, ry: new_ry }
						}
					}
				},
			)
			solve_target(target, next_rows)
		}
	}
}

to_row = |line| match line {
	"${label} is at ${x},${y}" => {
		rx = Rational.new(I128.from_str(x)?, 1)
		ry = Rational.new(I128.from_str(y)?, 1)
		Ok({ coeffs: Dict.single(label, one), rx, ry })
	}
	"${label} is ${x},${y} from ${src}" => {
		rx = Rational.new(I128.from_str(x)?, 1)
		ry = Rational.new(I128.from_str(y)?, 1)
		coeffs = Dict.empty() |> add_coeff(label, one) |> add_coeff(src, minus_one)
		Ok({ coeffs, rx, ry })
	}
	"${label} is between ${p1} and ${p2}" => {
		coeffs =
			Dict.empty()
				|> add_coeff(label, Rational.new(2, 1))
				|> add_coeff(p1, minus_one)
				|> add_coeff(p2, minus_one)
		Ok({ coeffs, rx: zero, ry: zero })
	}
	_ => Err(InvalidOperation)
}

parse = |input| input |> Str.trim |> Str.split_on("\n") |> List.map_try(to_row)

solve = |input, target| {
	rows = parse(input)?
	(rx, ry) = solve_target(target, rows)?
	Ok("${rx.to_str()},${ry.to_str()}")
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
