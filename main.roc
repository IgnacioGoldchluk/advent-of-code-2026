app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	roc: "0.1.0",
}

import Solutions/Day1 as Day1
import Solutions/Day2 as Day2
import Solutions/Day3 as Day3
import Solutions/Day4 as Day4
import Solutions/Day5 as Day5
import Solutions/Day6 as Day6
import Solutions/Day7 as Day7
import Solutions/Day8 as Day8
import Solutions/Day9 as Day9
import Solutions/Day10 as Day10
import Solutions/Day11 as Day11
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

	(part1, part2) = match day {
		"1" => (Day1.part1(input)?, Day1.part2(input)?)
		"2" => (Day2.part1(input)?, Day2.part2(input)?)
		"3" => (Day3.part1(input)?, Day3.part2(input)?)
		"4" => (Day4.part1(input)?, Day4.part2(input)?)
		"5" => (Day5.part1(input)?, Day5.part2(input)?)
		"6" => (Day6.part1(input)?, Day6.part2(input)?)
		"7" => (Day7.part1(input)?, Day7.part2(input)?)
		"8" => (Day8.part1(input)?, Day8.part2(input)?)
		"9" => (Day9.part1(input)?, Day9.part2(input)?)
		"10" => (Day10.part1(input)?, Day10.part2(input)?)
		"11" => (Day11.part1(input)?, Day11.part2(input)?)
		_ => ("Error", "Error")
	}

	_ = Stdout.line!("Part 1: ${part1}")
	_ = Stdout.line!("Part 2: ${part2}")
	Ok({})
}

main! = |args| run!(args)
