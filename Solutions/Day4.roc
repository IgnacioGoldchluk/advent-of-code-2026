Day4 :: {}.{
	part1 = |input| {
		input
			|> Str.trim
			|> Str.split_on("\n")
			|> List.map(|barcode| min_instructions(Str.to_utf8(barcode)))
			|> List.sum
			|> U64.to_str
			|> Ok
	}

	part2 = |input| {
		input
			|> Str.trim
			|> Str.replace_each("\n", "")
			|> Str.to_utf8
			|> min_instructions
			|> U64.to_str
			|> Ok
	}
}

min_instructions = |barcode| {
	instructions =
		(1..=barcode.len()).iter()
			|> List.from_iter
			|> List.find_first(
				|ins| {
					List.fold_try(
						barcode,
						(0, List.repeat('?', ins)),
						|(idx, colors), color| {
							match color {
								'?' => {
									Ok((idx + 1, colors))
								}
								other => {
									pos = idx % ins
									if colors.get(pos)? != '?' and colors.get(pos)? != other {
										Err(UnmatchedColor)
									} else {
										Ok((idx + 1, List.set(colors, pos, other)?))
									}
								}
							}
						},
					).is_ok()
				},
			)

	instructions.ok_or(barcode.len())
}

example = \\rgbrgbrgbr
	\\?rv
	\\o??v???y
	\\??bg?v??
	\\??b?????
	\\???

example2 = \\rro??
	\\?g
	\\?g???
	\\??r?????
	\\??g?
	\\??
	\\yy?v?o
	\\???v
	\\b?g??
	\\?y??v?or
	\\????r?o
	\\??
	\\?????
	\\?r??v?r
expect Day4.part1(example).is_eq(Ok("16"))
expect Day4.part2(example2).is_eq(Ok("16"))
