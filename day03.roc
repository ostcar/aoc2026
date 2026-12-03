import "day03.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	grid = parse(input)

	grid
		.fold_with_index(
			0,
			|acc_outer, line, line_idx| {
				line.fold_with_index(
					acc_outer,
					|acc, v, column_idx| {
						if (v != Tree) return acc
						trees_in_line(line, column_idx)
							.count_if(|t2| is_square(grid, line_idx, column_idx, t2))
							.plus(acc)
					},
				)
			},
		)
		.to_str()
		|> Ok
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	grid = parse(input)
	each_tree(
		grid,
		0.U64,
		|acc_outer, t1| {
			each_tree(
				grid,
				acc_outer,
				|acc_inner, t2| {
					if is_square_part2(grid, t1, t2) {
						acc_inner.plus(1)
					}
					else {
						acc_inner
					}
				},
			)
		},
	)
		.to_str()
		|> Ok
}

GridList : List([Tree, Ground])

Grid : List(GridList)

parse : Str -> Grid
parse = |input| {
	input
		.trim()
		.split_on("\n")
		.map(
			|line| {
				line
					.to_utf8()
					.map(|e| if (e == '#') Tree else Ground)
			},
		)
}

each_tree : Grid, acc, (acc, (U64, U64) -> acc) -> acc
each_tree = |grid, acc, fn| {
	grid
		.fold_with_index(
			acc,
			|acc_outer, line, line_idx| {
				line.fold_with_index(
					acc_outer,
					|acc_inner, v, column_idx| {
						if (v != Tree) return acc_inner
						fn(acc_inner, (column_idx, line_idx))
					},
				)
			},
		)
}

is_square : Grid, U64, U64, U64 -> Bool
is_square = |grid, line, t1, t2| {
	distance = t2 - t1
	bottom_line = grid.get(line + distance) ?? return False
	t3 = bottom_line.get(t1) ?? return False
	t4 = bottom_line.get(t2) ?? return False
	t3 == Tree and t4 == Tree
}

is_square_part2 : Grid, (U64, U64), (U64, U64) -> Bool
is_square_part2 = |grid, (t1_x, t1_y), (t2_x, t2_y)| {
	if (t2_x <= t1_x or t2_y < t1_y) return False
	distance_x = t2_x - t1_x
	distance_y = t2_y - t1_y
	t3_x = t2_x.minus_try(distance_y) ?? return False
	t3_y = t2_y + distance_x
	if (!is_tree(grid, (t3_x, t3_y))) return False

	t4_x = t1_x.minus_try(distance_y) ?? return False
	t4_y = t1_y + distance_x
	is_tree(grid, (t4_x, t4_y))
}

is_tree : Grid, (U64, U64) -> Bool
is_tree = |grid, (x, y)| {
	line = grid.get(y) ?? return False
	v = line.get(x) ?? return False
	v == Tree
}

trees_in_line : GridList, U64 -> List(U64)
trees_in_line = |line, start| {
	line
		.fold_with_index(
			[],
			|acc, e, index| {
				if (index <= start) return acc
				if (e != Tree) return acc
				acc.append(index)
			},
		)
}

expect {
	input =
		\\#...#
		\\.....
		\\.....
		\\.....
		\\#...#
	got = part1(input)?
	got == "1"
}

expect {
	input =
		\\.#..#
		\\.....
		\\.....
		\\.#..#
		\\.....
	got = part1(input)?
	got == "1"
}

expect {
	input =
		\\.....
		\\.....
		\\.##..
		\\.##..
		\\.....
	got = part1(input)?
	got == "1"
}

expect {
	input =
		\\#.###
		\\.##.#
		\\##.##
		\\.#.#.
		\\.##.#
	got = part1(input)?
	got == "1"
}

expect {
	input =
		\\#..#
		\\.##.
		\\.##.
		\\#..#
	got = part1(input)?
	got == "2"
}

expect {
	input =
		\\#...#
		\\.....
		\\..#.#
		\\.....
		\\#.#.#
	got = part1(input)?
	got == "2"
}

expect {
	input =
		\\#...#..
		\\.......
		\\..#...#
		\\.......
		\\#...#..
		\\.......
		\\..#...#
	got = part1(input)?
	got == "2"
}

expect {
	input =
		\\.##..
		\\.##.#
		\\.....
		\\#.##.
		\\..##.
	got = part1(input)?
	got == "2"
}

expect {
	input =
		\\#.#.#
		\\.....
		\\#.#.#
		\\.....
		\\#.#.#
	got = part1(input)?
	got == "5"
}

expect {
	input =
		\\#####
		\\#####
		\\#####
		\\#####
		\\#####
	got = part1(input)?
	got == "30"
}

expect {
	input =
		\\#...#
		\\.....
		\\.....
		\\.....
		\\#...#
	got = part2(input)?
	got == "1"
}

expect {
	input =
		\\.#...
		\\....#
		\\.....
		\\#....
		\\...#.
	got = part2(input)?
	got == "1"
}

expect {
	input =
		\\..#..
		\\.....
		\\#...#
		\\.....
		\\..#..
	got = part2(input)?
	got == "1"
}

expect {
	input =
		\\....#..
		\\.......
		\\#......
		\\.......
		\\......#
		\\.......
		\\..#....
	got = part2(input)?
	got == "1"
}

expect {
	input =
		\\#..#..#
		\\.......
		\\.......
		\\#..#..#
		\\.......
		\\.......
		\\#..#..#
	got = part2(input)?
	got == "6"
}

expect {
	input =
		\\..#....
		\\....#..
		\\.#....#
		\\...#...
		\\#....#.
		\\..#....
		\\....#..
	got = part2(input)?
	got == "6"
}

expect {
	input =
		\\#.###
		\\.##.#
		\\##.##
		\\.#.#.
		\\.##.#
	got = part2(input)?
	got == "5"
}

expect {
	input =
		\\#######
		\\#######
		\\#######
		\\#######
		\\#######
		\\#######
		\\#######
	got = part2(input)?
	got == "196"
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
