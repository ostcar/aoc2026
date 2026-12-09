import "day09.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	input
		|> parse_input()?
		|> fill_many
		|> grid_count
		.to_str()
		|> Ok
}

debug_grid = |v| {
	dbg ("\n${grid_to_str(v)}")
	v
}

debug = |v| {
	dbg (v)
	v
}

grid_count = |grid| {
	grid_fold(
		grid,
		0,
		|acc, piece, (x, y)| {
			p = match piece {
				AboveBelow => 2
				LeftRight => 3
				BelowRight => 5
				BelowLeft => 7
				AboveRight => 11
				AboveLeft => 13
				Wall | Unknown => 0
			}
			acc + p * (1 + x * 1000 + y)
		},
	)
}

expect {
	input =
		\\F
	grid = parse_input(input)?
	got = grid_count(grid)
	got == 5
}

expect {
	input =
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\###
		\\##J
	grid = parse_input(input)?
	got = grid_count(grid)
	got == 26338
}

expect {
	input =
		\\F-7
		\\|#|
		\\L-J
	grid = parse_input(input)?
	got = grid_count(grid)
	got == 50104
}

expect {
	input =
		\\F-7#F7
		\\L.....
		\\F..JF.
		\\L..7..
		\\F.....
		\\L-J#LJ
	grid = parse_input(input)?
	got = grid_count(grid)
	got == 290521
}

part2 : Str -> Try(Str, _)
part2 = |_input| {
	Err(Todo("Day2"))
}

fill_many = |grid| {
	match fill_pieces(grid) {
		Changed(new_grid) => fill_many(new_grid)
		Unchanged => grid
	}
}

fill_pieces : Grid -> [Changed(Grid), Unchanged]
fill_pieces = |grid| {
	grid_map(
		grid,
		|cur_grid, piece, pos| {
			if (piece != Unknown) return piece

			neighbors = neighbor_connections(cur_grid, pos)
			unknown_count = count_unknown(neighbors)
			connection_count = count_connection(neighbors)
			if connection_count == 2 {
				match neighbors {
					(Connection, Connection, _, _) => AboveRight
					(Connection, _, Connection, _) => AboveBelow
					(Connection, _, _, Connection) => AboveLeft
					(_, Connection, Connection, _) => BelowRight
					(_, Connection, _, Connection) => LeftRight
					(_, _, Connection, Connection) => BelowLeft
					_ => Unknown
				}
			} else if unknown_count == 2 and connection_count == 0 {
				match neighbors {
					(Unknown, Unknown, _, _) => AboveRight
					(Unknown, _, Unknown, _) => AboveBelow
					(Unknown, _, _, Unknown) => AboveLeft
					(_, Unknown, Unknown, _) => BelowRight
					(_, Unknown, _, Unknown) => LeftRight
					(_, _, Unknown, Unknown) => BelowLeft
					_ => Unknown
				}
			} else if unknown_count == 1 and connection_count == 1 {
				match neighbors {
					(Unknown, Connection, _, _) | (Connection, Unknown, _, _) => AboveRight
					(Unknown, _, Connection, _) | (Connection, _, Unknown, _) => AboveBelow
					(Unknown, _, _, Connection) | (Connection, _, _, Unknown) => AboveLeft
					(_, Unknown, Connection, _) | (_, Connection, Unknown, _) => BelowRight
					(_, Unknown, _, Connection) | (_, Connection, _, Unknown) => LeftRight
					(_, _, Connection, Unknown) | (_, _, Unknown, Connection) => BelowLeft
					_ => Unknown
				}
			} else Unknown
		},
	)
}

count_unknown = |(above, left, below, right)| [above, left, below, right].count_if(|p| p == Unknown)

count_connection = |(above, left, below, right)| [above, left, below, right].count_if(|p| p == Connection)

neighbor_connections = |grid, (x, y)| {
	above = match grid_get(grid, (x, y - 1)) {
		AboveBelow | BelowLeft | BelowRight => Connection
		Unknown => Unknown
		_ => Noconnection
	}
	right = match grid_get(grid, (x + 1, y)) {
		AboveLeft | LeftRight | BelowLeft => Connection
		Unknown => Unknown
		_ => Noconnection
	}
	below = match grid_get(grid, (x, y + 1)) {
		AboveBelow | AboveLeft | AboveRight => Connection
		Unknown => Unknown
		_ => Noconnection
	}
	left = match grid_get(grid, (x - 1, y)) {
		AboveRight | LeftRight | BelowRight => Connection
		Unknown => Unknown
		_ => Noconnection
	}
	(above, right, below, left)
}

grid_get : Grid, Pos -> Piece
grid_get = |grid, (x, y)| {
	line = grid.get(y.to_u64_wrap()) ?? return Wall
	line.get(x.to_u64_wrap()) ?? return Wall
}

grid_set = |grid, (x, y), value| {
	grid.update(
		y,
		|line| {
			line.set(x, value) ?? crash "a List.update_try function would be nice"
		},
	) ?? crash "out of bounce"
}

grid_fold : Grid, state, (state, Piece, Pos -> state) -> state
grid_fold = |grid, init, fn| {
	grid.fold_with_index(
		init,
		|acc_out, line, y| {
			line.fold_with_index(
				acc_out,
				|acc, piece, x| {
					fn(acc, piece, (x.to_i64_wrap(), y.to_i64_wrap()))
				},
			)
		},
	)
}

grid_map : Grid, (Grid, Piece, Pos -> Piece) -> [Changed(Grid), Unchanged]
grid_map = |grid, fn| {
	(changed, new_grid) = grid.fold_with_index(
		(Unchanged, grid),
		|acc_out, line, y| {
			line.fold_with_index(
				acc_out,
				|(change, acc_grid), piece, x| {
					new = fn(acc_grid, piece, (x.to_i64_wrap(), y.to_i64_wrap()))
					if new == piece {
						(change, acc_grid)
					} else {
						(Changed, grid_set(acc_grid, (x, y), new))
					}
				},
			)
		},
	)
	match changed {
		Changed => Changed(new_grid)
		Unchanged => Unchanged
	}
}

grid_to_str = |grid| {
	grid.map(
		|line| {
			line.map(
				|piece| {
					match piece {
						Wall => '#'
						Unknown => '.'
						AboveBelow => '|'
						LeftRight => '-'
						BelowRight => 'F'
						BelowLeft => '7'
						AboveRight => 'L'
						AboveLeft => 'J'
					}
				},
			)
				|> Str.from_utf8_lossy
		},
	)
		|> Str.join_with("\n")
}

Pos : (I64, I64)

Piece : [Wall, AboveBelow, LeftRight, AboveLeft, BelowLeft, BelowRight, AboveRight, Unknown]

Grid : List(List(Piece))

parse_input : Str -> Try(Grid, _)
parse_input = |input| {
	input
		.to_utf8()
		.split_on('\n')
		.map_try(
			|line| {
				line.map_try(
					|e| {
						match e {
							'#' => Wall
							'.' => Unknown
							'|' => AboveBelow
							'-' => LeftRight
							'F' => BelowRight
							'7' => BelowLeft
							'L' => AboveRight
							'J' => AboveLeft
							_ => return Err(UnknownPiece(e))
						}
							|> Ok
					},
				)
			},
		)
}

example_input =
	\\...#..
	\\......
	\\F...F.
	\\L..7..
	\\......
	\\...#..

expect {
	got = part1(example_input)?
	got == "290521"
}

expect {
	got = part2(example_input)?
	got == "662985"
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
