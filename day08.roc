import "day08.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	{ seed, start, len } = parse_input(input)?
	longer = make_longer(seed, 1, start + len)
	get_password(longer, seed.len(), start, len)
		|> Str.from_utf8()?
		|> Ok
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	{ seed, start: real_start, len } = parse_input(input)?
	start = real_start + 100000000000000
	(needed, _) = count_one_to_n_reverted(start * 4) # This is more like a guess
	longer = make_longer(seed, 1, needed)
	get_password(longer, seed.len(), start, len)
		|> Str.from_utf8()?
		|> Ok
}

get_password : List(U8), U64, U64, U64 -> List(U8)
get_password = |elements, seed_length, start, len| {
	(start..<start + len).iter().map(
		|n| {
			get_char(elements, n - 1, seed_length)
		},
	)
		|> List.from_iter
}

get_char : List(U8), U64, U64 -> U8
get_char = |elements, pos, seed_length| {
	(start_pos, rest) = count_one_to_n_reverted(pos - seed_length)
	block = elements.sublist({ start: start_pos, len: start_pos + 1 }).rev()
	expect elements.len() >= start_pos + start_pos + 1
	block.get(rest) ?? crash "not in list ${rest.to_str()}"
}

expect {
	seed = "abcde".to_utf8()
	full = make_longer(seed, 1, 1000)
	all_match =
		(5..<1000).iter()
			|> List.from_iter
			.all(
				|pos| get_char(full, pos, seed.len()) == (full.get(pos) ?? 0),
			)
	all_match
}

expect {
	pos = 100
	elements = "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeaccedceacbedeaccbedceacbedeaaacbedceacbede".to_utf8()
	got = get_char(elements, pos, 5)
	exp = elements.get(pos)?
	# dbg [got] |> Str.from_utf8_lossy
	# dbg [exp] |> Str.from_utf8_lossy
	got == exp
}

## This as an idea to calc the list in a faster way. Did not work and
## make_longer was fast enough.
##
## Make I will fix it later.
calc_fast = |long_seed, n, until, cur| {
	if (n > until) return cur

	if n == 1 {
		next = long_seed.take_first(1)
		calc_fast(long_seed.drop_first(1), n + 1, until, next)
	} else {
		first = long_seed.get(0) ?? crash ("impossible")
		second = long_seed.get(1) ?? crash ("impossible")

		# TODO: if cur would be reversed, append could be used instead of prepend
		next = cur.drop_last(1)
			.prepend(first)
			.prepend(second)

		calc_fast(long_seed.drop_first(2), n + 1, until, next)
	}
}

## count_one_to_n_reverted is the formular for 1+2+3+... `(n*(n+1)/2)` but
## reverted. For a number like 5000, it returns (99,50), because 1+2+3...+99 =
## 4950. The second argument is the rest. How mutch is missing until the input.
count_one_to_n_reverted = |s| {
	r = ((-1 + Dec.sqrt(1 + 8 * s.to_dec())) / 2)
	n = r.to_u64_wrap()
	before = (n * (n + 1)) / 2
	(n, s - before)
}

make_longer : List(U8), U64, U64 -> List(U8)
make_longer = |seed, n, until| {
	if (seed.len() > until) return seed
	part = seed.sublist({ start: n - 1, len: n }).rev()
	make_longer(seed.concat(part), n + 1, until)
}

parse_input : Str -> Try(_, _)
parse_input = |input| {
	match input.split_on("\n") {
		["Seed: ${seed}", "Password start: ${start}", "Password length: ${length}"] => {
			{
				seed: seed.to_utf8(),
				start: U64.from_str(start)?,
				len: U64.from_str(length)?,
			}
				|> Ok
		}
		_ => Err(InvalidInput)
	}
}

example_input =
	\\Seed: abcde
	\\Password start: 60
	\\Password length: 8

expect {
	got = part1(example_input)?
	got == "dceacbed"
}

expect {
	got = part2(example_input)?
	got == "edebcaac"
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
