import "day02.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	input
		.trim()
		.to_utf8()
		.map_try(
			|c| {
				match c {
					'r' => 0
					'o' => 1
					'y' => 2
					'g' => 3
					'b' => 4
					'v' => 5
					_ => return Err(InvalidInput(c))
				}
					|> Ok
			},
		)?
		.fold(
			(0.U64, 0.U8),
			|(v, last), cur| {
				step = ((cur + 6) - last) % 6
				if (step == 0) return (v + 6, cur)
				(v + step.to_u64(), cur)
			},
		).0
		.to_str()
		|> Ok
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	letter_count =
		input
			.trim()
			.to_utf8()
			.fold(
				Dict.empty(),
				|acc, c| {
					acc.update(
						c,
						|may_value| {
							match may_value {
								Ok(v) => Ok(v + 1)
								Err(_) => Ok(1)
							}
						},
					)
				},
			)

	# Start with 1 to compensate, that letter_distance removes 1
	(1.I64).plus(letter_distance(letter_count, 'r'))
		.plus(letter_distance(letter_count, 'v'))
		.plus(letter_distance(letter_count, 'b'))
		.plus(letter_distance(letter_count, 'g'))
		.plus(letter_distance(letter_count, 'y'))
		.plus(letter_distance(letter_count, 'o'))
		.plus(fillup(letter_count))
		.to_str()
		|> Ok
}

letter_distance = |letter_count, c| {
	v = letter_count.get(c) ?? 0
	v * 6 - 1
}

## Returns a number, if the last letters in letter_count are missing. 0 if no
## letter is missing, 1 if o is missing 2 if o and y is missing and so on.
fillup = |letter_count| {
	if (letter_count.contains('o')) return 0
	if (letter_count.contains('y')) return 1
	if (letter_count.contains('g')) return 2
	if (letter_count.contains('b')) return 3
	if (letter_count.contains('v')) return 4
	5
}

expect {
	got = part1("obbvb")?
	got == "16"
}

expect {
	got = part1("roygbv")?
	got == "11"
}

expect {
	got = part1("vbgyor")?
	got == "30"
}

expect {
	got = part1("vvvvvv")?
	got == "35"
}

expect {
	got = part2("rybryb")?
	dbg (got)
	got == "32"
}

expect {
	got = part2("vrvbvg")?
	got == "33"
}

expect {
	got = part2("groovyyoyo")?
	got == "55"
}

expect {
	got = part2("roygbvroygbvroygbv")?
	got == "103"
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
