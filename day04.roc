import "day04.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	input
		.trim()
		.to_utf8()
		.split_on('\n')
		.fold(0, |acc, list| find_shortest_chunk(list) + acc)
		.to_str()
		|> Ok
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	input
		.trim()
		.to_utf8()
		.drop_if(|e| e == '\n')
		|> find_shortest_chunk
		.to_str()
		|> Ok
}

find_shortest_chunk : List(U8) -> U64
find_shortest_chunk = |list| {
	(1..=list.len()).iter()
		|> List.from_iter
		.find_first(
			|n| {
				all_equal(list.chunks_of(n))
			},
		) ?? list.len().plus(1)
		.minus(1)
}

all_equal : List(List(U8)) -> Bool
all_equal = |list_of_lists| {
	match (list_of_lists) {
		[first, .. as rest] => all_equal_helper(rest, first)
		_ => True
	}
}

all_equal_helper : List(List(U8)), List(U8) -> Bool
all_equal_helper = |list_of_lists, cmp| {
	match (list_of_lists) {
		[list, .. as rest] => {
			match compare(cmp, list) {
				Equal(new_cmp) => all_equal_helper(rest, new_cmp)
				NotEqual => False
			}
		}
		_ => True
	}
}

compare : List(U8), List(U8) -> [Equal(List(U8)), NotEqual]
compare = |list1, list2| {
	# `match (list1, list2)` is not implemeted
	# Iter.map2 does not exist
	# List.map2_until does not exist.
	# Since the imput strings are short, I think this is ok
	List.map2(
		list1,
		list2,
		|e1, e2| {
			match (e1, e2) {
				('?', '?') => Equal('?')
				('?', a) => Equal(a)
				(a, '?') => Equal(a)
				(a, b) => if (a == b) Equal(a) else NotEqual
			}
		},
	).fold(
		Equal([]),
		|acc, e| {
			match acc {
				NotEqual => NotEqual
				Equal(list) => {
					match e {
						NotEqual => NotEqual
						Equal(c) => Equal(list.append(c))
					}
				}
			}
		},
	)
}

expect {
	input =
		\\rgbrgbrgbr
		\\?rv
		\\o??v???y
		\\??bg?v??
		\\??b?????
		\\???
	got = part1(input)?
	got == "16"
}

expect {
	input =
		\\rro??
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
	got = part2(input)?
	got == "16"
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
