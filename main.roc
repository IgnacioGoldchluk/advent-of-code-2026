app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	roc: "0.1.0",
}

import Solutions/Day0 as Day0
import cli.OsStr
import cli.Path
import cli.Stdout

run! = |args| {
	day = match args {
		[first, second, ..] if first == "--" => Ok(OsStr.display(second))
		[first, ..] => Ok(OsStr.display(first))
		[] => Err(MissingDay)
	}?

	input = Path.read_utf8!("inputs/day${day}")?

	match day {
		"0" => {
			p1 = Day0.part1(input)?
			p2 = Day0.part2(input)?
			Stdout.line!("Part 1: ${p1.to_str()}")?
			Stdout.line!("Part 2: ${p2.to_str()}")?
			Ok({})
		}
		_ => Err(UnsupportedDay(day))
	}
}

main! = |args| run!(args)
