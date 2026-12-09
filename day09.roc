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

part2 : Str -> Try(Str, _)
part2 = |input| {
	input
		|> parse_input()?
		|> part2_helper()?
		|> grid_count
		.to_str()
		|> Ok
}

part2_helper : Grid -> Try(Grid, _)
part2_helper = |grid| {
	better_grid = fill_many(grid)
	if (grid_is_finished(better_grid)) return Ok(better_grid)

	match grid_find_first_unknown(better_grid) {
		Err(NotFound) => {
			Err(NotFinishedButNoUnknown)
		}
		Ok(first_unknown_pos) => {
			possible = possible_pieces(better_grid, first_unknown_pos)
			find_first_ok_map(
				possible,
				|p| {
					grid_set(better_grid, first_unknown_pos, p)
						|> part2_helper
				},
			)
		}
	}
}

find_first_ok_map : List(a), (a -> Try(b, _)) -> Try(b, [Missing])
find_first_ok_map = |list, fn| {
	match list {
		[] => Err(Missing)
		[first, .. as rest] => {
			match fn(first) {
				Ok(value) => Ok(value)
				Err(_) => find_first_ok_map(rest, fn)
			}
		}
	}
}

possible_pieces = |grid, pos| {
	neighbors = neighbor_connections(grid, pos)
	if (count_connection(neighbors) != 1) return [] # I think we can work by only filling unknown with a known connection.

	# There as to be at 2 or 3 unknown. fill_pieces would have found cases with
	# only one unknown.
	match neighbors {
		(Connection, Unknown, Unknown, Unknown) => [AboveRight, AboveBelow, AboveLeft]
		(Connection, Noconnection, Unknown, Unknown) => [AboveBelow, AboveLeft]
		(Connection, Unknown, Noconnection, Unknown) => [AboveRight, AboveLeft]
		(Connection, Unknown, Unknown, Noconnection) => [AboveRight, AboveBelow]

		(Unknown, Connection, Unknown, Unknown) => [AboveRight, BelowRight, LeftRight]
		(Noconnection, Connection, Unknown, Unknown) => [BelowRight, LeftRight]
		(Unknown, Connection, Noconnection, Unknown) => [AboveRight, LeftRight]
		(Unknown, Connection, Unknown, Noconnection) => [AboveRight, BelowRight]

		(Unknown, Unknown, Connection, Unknown) => [AboveBelow, BelowRight, BelowLeft]
		(Noconnection, Unknown, Connection, Unknown) => [BelowRight, LeftRight]
		(Unknown, Noconnection, Connection, Unknown) => [AboveBelow, LeftRight]
		(Unknown, Unknown, Connection, Noconnection) => [AboveBelow, BelowRight]

		(Unknown, Unknown, Unknown, Connection) => [AboveLeft, LeftRight, BelowLeft]
		(Noconnection, Unknown, Unknown, Connection) => [LeftRight, BelowLeft]
		(Unknown, Noconnection, Unknown, Connection) => [AboveLeft, BelowLeft]
		(Unknown, Unknown, Noconnection, Connection) => [AboveLeft, LeftRight]
		_ => []
	}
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

count_unknown = |(above, right, below, left)| [above, right, below, left].count_if(|p| p == Unknown)

count_connection = |(above, right, below, left)| [above, right, below, left].count_if(|p| p == Connection)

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

grid_set : Grid, Pos, Piece -> Grid
grid_set = |grid, (x, y), value| {
	grid.update(
		y.to_u64_wrap(),
		|line| {
			line.set(x.to_u64_wrap(), value) ?? crash "a List.update_try function would be nice"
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
					pos = (x.to_i64_wrap(), y.to_i64_wrap())
					new = fn(acc_grid, piece, pos)
					if new == piece {
						(change, acc_grid)
					} else {
						(Changed, grid_set(acc_grid, pos, new))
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

grid_find_first_unknown : Grid -> Try(Pos, [NotFound])
grid_find_first_unknown = |grid| {
	y = grid.find_first_index(|line| line.contains(Unknown))?
	line = grid.get(y) ?? crash "impossible"
	x = line.find_first_index(|piece| piece == Unknown)?
	Ok((x.to_i64_wrap(), y.to_i64_wrap()))
}

grid_find_first_connection : Grid -> Try(Pos, [NotFound])
grid_find_first_connection = |grid| {
	y = grid.find_first_index(|line| line.contains(BelowRight))?
	line = grid.get(y) ?? crash "impossible"
	x = line.find_first_index(|piece| piece == BelowRight)?
	Ok((x.to_i64_wrap(), y.to_i64_wrap()))
}

grid_count_connections = |grid| {
	grid.fold(
		0,
		|acc, line| {
			acc + line.count_if(|p| p != Wall and p != Unknown)
		},
	)
}

grid_is_finished = |grid| {
	(x, y) = grid_find_first_connection(grid) ?? crash "no way"
	match grid_folow(grid, (x, y), (x + 1, y), Left, 1) {
		Unfinished => False
		Circle(count) => {
			count == grid_count_connections(grid)
		}
	}
}

expect {
	input =
		\\F-7#F7
		\\L7|FJ|
		\\FJLJFJ
		\\L7F7L7
		\\FJ|L7|
		\\L-J#LJ
	grid = parse_input(input)?
	grid_is_finished(grid)
}

expect {
	input =
		\\F-7#F7
		\\L-JFJ|
		\\F--JFJ
		\\L--7L7
		\\F-7L7|
		\\L-J#LJ
	grid = parse_input(input)?
	grid_is_finished(grid) == False
}

grid_folow = |grid, start, pos, from, count| {
	if (pos == start) return Circle(count)
	(x, y) = pos
	piece = grid_get(grid, pos)
	match (from, piece) {
		(_, Unknown) | (_, Wall) => Unfinished
		(Right, AboveRight) | (Below, AboveBelow) | (Left, AboveLeft) => grid_folow(grid, start, (x, y - 1), Below, count + 1)
		(Above, AboveRight) | (Left, LeftRight) | (Below, BelowRight) => grid_folow(grid, start, (x + 1, y), Left, count + 1)
		(Above, AboveBelow) | (Right, BelowRight) | (Left, BelowLeft) => grid_folow(grid, start, (x, y + 1), Above, count + 1)
		(Above, AboveLeft) | (Right, LeftRight) | (Below, BelowLeft) => grid_folow(grid, start, (x - 1, y), Right, count + 1)
		_ => crash "impossible follow from ${Str.inspect(from)} with peace ${Str.inspect(piece)}, at ${Str.inspect(pos)}, after ${Str.inspect(count)}"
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
	dbg (got)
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
