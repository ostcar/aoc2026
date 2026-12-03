import "day01.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	by_amount(input, |list| list.sort_by_reversed(|(_, v)| v))
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	by_amount(input, |list| list.sort_by(|(_, v)| v))
}

by_amount = |input, order| {
	input
		.trim()
		.split_on("\n")
		.map_try(U64.from_str)?
		.fold(
			Dict.empty(),
			|acc, n| {
				acc.update(
					n,
					|may_value| {
						match may_value {
							Ok(v) => Ok(v + 1)
							Err(_) => Ok(1)
						}
					},
				)
			},
		)
		.to_list()
		|> order
		.take_first(3)
		.fold(1, |acc, (n, _)| acc * n)
		.to_str()
		|> Ok
}

example_input =
	\\57
	\\57
	\\55
	\\57
	\\76
	\\78
	\\57
	\\45
	\\43
	\\78
	\\43
	\\76
	\\43
	\\78
	\\57
	\\45
	\\57
	\\76
	\\43
	\\43
	\\76
	\\

expect {
	got = part1(example_input)?
	got == "186276"
}

expect {
	got = part2(example_input)?
	got == "193050"
}

main! : List(Str) => Try({}, [Exit(I8)])
main! = |args| {
	run!(args).map_err!(
		|err| {
			echo!("${Str.inspect(err)}\n")
			Exit(1)
		},
	)
}

run! : List(Str) => Try({}, _)
run! = |args| {
	input = puzzle_input.trim()
	result = match parse_args(args) {
		Part1 => part1(input)?
		Part2 => part2(input)?
		Both => {
			"day1: ${part1(input)?}\n\nday2: ${part2(input)?}"
		}
		Help(message) => message
	}
	echo!("${result}\n")
	Ok({})
}

parse_args = |args| {
	if args.contains("-h") {
		message =
			\\Solution for aoc2026
			\\
			\\The default is to run the solution for both parts. To only run one part, use the arguments `1` or `2`.
		Help(message)
	} else if args.contains("1") {
		Part1
	} else if args.contains("2") {
		Part2
	} else {
		Both
	}
}
