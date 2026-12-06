import "day06.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| input
	|> parse_input()?
	|> remove_borders
	.to_str()
	|> Ok

remove_borders : Connections -> U64
remove_borders = |connections| {
	if connections.len() == 1 {
		return connections.keys().first() ?? crash "impossible"
	}

	borders = find_border(connections)
	var $connections = connections
	for (key, value) in $connections {
		if borders.contains(key) {
			$connections = $connections.remove(key)
		} else {
			$connections = $connections.insert(key, value.drop_if(|e| borders.contains(e)))
		}
	}

	remove_borders($connections)
}

find_border : Connections -> List(U64)
find_border = |connection| connection
	.fold([], |acc, key, value| if (value.len() < 4) acc.append(key) else acc)

Pos : (I64, I64)

Grid : Dict((I64, I64), U64)

Connections : Dict(U64, List(U64))

part2 : Str -> Try(Str, _)
part2 = |input| {
	connections = parse_input(input)?
	(start_corner, (e1, e2)) = find_first_corner(connections)?

	starter_grid = [
		((0, 0), start_corner),
		((0, 1), e1),
		((1, 0), e2),
	]
		|> Dict.from_list
		|> fill_pos(connections, (1, 1))?

	# TODO: I know the length of the input is 41. It would be nice, if the code
	# would work with a variable size input.
	grid = (2.I64..<41).iter()
		|> List.from_iter
		.fold_try(
			starter_grid,
			|acc, n| {
				fill_square(acc, connections, n)
			},
		)?

	pos1 = (47, 30)
	pos2 = (29, 59)
	pos3 = (56, 35)

	my_pos1 = grid.to_list().find_first(|(_pos, value)| value == 1)?.0
	my_pos2 = grid.to_list().find_first(|(_pos, value)| value == 2)?.0
	my_pos3 = grid.to_list().find_first(|(_pos, value)| value == 3)?.0

	vec1 = (pos1.0 - my_pos1.0, pos1.1 - my_pos1.1)

	updated2 = (my_pos2.0 + vec1.0, my_pos2.1 + vec1.1)
	updated3 = (my_pos3.0 + vec1.0, my_pos3.1 + vec1.1)

	if updated2 != pos2 or updated3 != pos3 {
		return Err(Sorry("Sorry, it worked for me..."))
	}

	my_pos_2026 = grid.to_list().find_first(|(_pos, value)| value == 2026)?.0
	updated_2026 = (my_pos_2026.0 + vec1.0, my_pos_2026.1 + vec1.1)
	Ok("${updated_2026.0.to_str()},${updated_2026.1.to_str()}")
}

fill_square : Grid, Connections, I64 -> Try(Grid, _)
fill_square = |grid, connections, len| {
	if (len < 2) return Err(OnlyWorksOnTwoOrGreater)

	(0.I64..<len)
		.iter()
		|> List.from_iter
		.fold_try(
			grid,
			|acc, n| {
				acc
					|> fill_pos(connections, (len, n))?
					|> fill_pos(connections, (n, len))?
					|> Ok
			},
		)?
		|> fill_pos(connections, (len, len))
}

fill_pos : Grid, Connections, Pos -> Try(Grid, _)
fill_pos = |grid, connections, (x, y)| {
	if x == 0 {
		fill_left_line(grid, connections, y)
	} else if y == 0 {
		fill_top_line(grid, connections, x)
	} else {
		fill_corner(grid, connections, (x, y))
	}
}

## Fills a position at the top border of the grid.
##
## Expects that the position left, left of left and below left are already set.
fill_top_line : Grid, Connections, I64 -> Try(Grid, _)
fill_top_line = |grid, connections, x| {
	left = grid.get((x - 1, 0))?
	left_connections = connections.get(left)?
	left_left = grid.get((x - 2, 0))?
	left_bottom = grid.get((x - 1, 1))?

	new_value = left_connections.find_first(
		|e| {
			e != left_left and e != left_bottom
		},
	)?
	Ok(grid.insert((x, 0), new_value))
}

## Fills a position at the left border of the grid.
##
## Expects that the position top, top of top and right of top are already set.
fill_left_line : Grid, Connections, I64 -> Try(Grid, _)
fill_left_line = |grid, connections, y| {
	top = grid.get((0, y - 1))?
	top_connections = connections.get(top)?
	top_top = grid.get((0, y - 2))?
	top_right = grid.get((1, y - 1))?

	new_value = top_connections.find_first(
		|e| {
			e != top_top and e != top_right
		},
	)?
	Ok(grid.insert((0, y), new_value))
}

## Fills a position of the grid
##
## Expects that the position on top and left are already set.
fill_corner : Grid, Connections, Pos -> Try(Grid, _)
fill_corner = |grid, connections, (x, y)| {
	top = grid.get((x, y - 1))?
	top_connections = connections.get(top)?
	left = grid.get((x - 1, y))?
	left_connections = connections.get(left)?
	top_left = grid.get((x - 1, y - 1))?

	corner_value = top_connections.find_first(
		|e| {
			if (e == top_left) return False
			left_connections.contains(e)
		},
	)?
	Ok(grid.insert((x, y), corner_value))
}

find_first_corner : Connections -> Try((U64, (U64, U64)), _)
find_first_corner = |dict| {
	(corner, list) =
		dict
			.to_list()
			.find_first(|(_key, value)| value.len() == 2)?

	next = match list {
		[a, b] => (a, b)
		_ => return Err(Impossible)
	}
	Ok((corner, next))
}

parse_input : Str -> Try(Connections, _)
parse_input = |input| input
	.split_on("\n")
	.map_try(parse_line)?
	.fold(
		Dict.empty(),
		|dict_outer, (n1, list)| list.fold(
			dict_outer,
			|dict, n2| add_to_dict_both_sides(dict, n1, n2),
		),
	)
	.map(|_k, v| v.to_list())
	|> Ok

parse_line : Str -> Try((U64, List(U64)), _)
parse_line = |line| {
	{ before, after } = line.split_first("-")?
	n1 = U64.from_str(before)?
	list = after.split_on(",").map_try(|e| U64.from_str(e))?
	Ok((n1, list))
}

add_to_dict_both_sides = |dict, a, b| {
	dict.update(
		a,
		|value| {
			match value {
				Ok(set) => Ok(set.insert(b))
				Err(Missing) => Ok(Set.single(b))
			}
		},
	).update(
		b,
		|value| {
			match value {
				Ok(set) => Ok(set.insert(a))
				Err(Missing) => Ok(Set.single(a))
			}
		},
	)
}

example_input =
	\\7-8
	\\6-9,8
	\\1-4,6
	\\5-7,6,2
	\\9-2,4
	\\3-1
	\\8-3

expect {
	got = part1(example_input)?
	got == "6"
}

expect {
	got = part2(example_input)?
	got == "TODO"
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
