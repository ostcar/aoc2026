import "day04.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	input
		.to_utf8()
		.split_on('\n')
		.fold(0, |acc, list| find_shortest_chunk(list) + acc)
		.to_str()
		|> Ok
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	input
		.to_utf8()
		.drop_if(|e| e == '\n')
		|> find_shortest_chunk
		.to_str()
		|> Ok
}

## The idea is to cut the input to chunks with List.chunks_of(n). First chunks
## of one element, then chunks of two elements and so on. For each chunk-len,
## check, if all chunks are equal. '?' are jokers, that are allways equal.
find_shortest_chunk : List(U8) -> U64
find_shortest_chunk = |list| {
	(1..=list.len()).iter()
		|> List.from_iter
		.find_first(|n| all_equal(list.chunks_of(n))) ?? list.len()
}

## The input is a list of chunks: [[rgb],[rgb],[rgb]]. The function returns
## True, if all chunks are equal. I uses the custom `compare` function, that
## handles '?' as jokers.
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

## Two lists are equal, if all elements are equal. '?' are jokers, that are
## allways equal. If one list is longer then only the elements of the shorter
## list are used. As if the longer list gets a padding of '?'.
##
## If a joker was compared to a concret value, it becomes this value. Returns a
## new list, where all used jokers are changed to there concret value.
compare : List(U8), List(U8) -> [Equal(List(U8)), NotEqual]
compare = |list1, list2| {
	compare_helper(list1, list2, List.with_capacity(list1.len()))
}

compare_helper : List(U8), List(U8), List(U8) -> [Equal(List(U8)), NotEqual]
compare_helper = |list1, list2, result| {
	match (list1, list2) {
		([e1, .. as rest1], [e2, .. as rest2]) => {
			match (e1, e2) {
				('?', '?') => compare_helper(rest1, rest2, result.append('?'))
				('?', a) | (a, '?') => compare_helper(rest1, rest2, result.append(a))
				(a, b) if a == b => compare_helper(rest1, rest2, result.append(a))
				_ => NotEqual
			}
		}
		_ => Equal(result)
	}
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
