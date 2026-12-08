import "day07.input" as puzzle_input : Str

part1 : Str -> Try(Str, _)
part1 = |input| {
	parse_input(input)?
		|> look_for("SHOVEL", Dict.empty(), [])
		.map_ok(|(x, y)| "${x.to_str()},${y.to_str()}")
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	instructions = parse_input(input)?
		|> add_instructions
	cache = build_cache(instructions, Dict.empty())
	dbg cache.len()
	got = look_for(instructions, "X", cache, [])?
	Ok(Str.inspect(got))
	# dbg (got)

	# all = find_related_instructions(i1, idx, "X", Set.empty(), Dict.empty())?.1

	# i1
	# 	|> look_for("X")
	# 	.map_ok(|(x, y)| "${x.to_str()},${y.to_str()}")
	# Err(ToDo("part2"))
}

build_cache : Instructions, Dict(Str, Pos) -> Dict(Str, Pos)
build_cache = |instructions, cache| {
	new_cache = instructions.keys().keep_oks(
		|thing| {
			pos = look_for(instructions, thing, cache, [])?
			Ok((thing, pos))
		},
	)
		|> Dict.from_list
	if new_cache.len() != cache.len() {
		build_cache(instructions, new_cache)
	} else {
		new_cache
	}
}

build_index : Instructions -> Dict(Str, Set(Str))
build_index = |instructions| {
	instructions.fold(
		Dict.empty(),
		|acc_outer, thing, instr_list| {
			instr_list.fold(
				acc_outer,
				|acc, instr| {
					match instr {
						Position(_) => insert_to(acc, thing, thing)
						RelativeTo(other, _pos) => {
							acc
								|> insert_to(thing, other)
								|> insert_to(other, thing)
						}
						Between(other1, other2) => {
							acc
								|> insert_to(thing, other1)
								|> insert_to(thing, other2)
								|> insert_to(other1, thing)
								|> insert_to(other1, other2)
								|> insert_to(other2, thing)
								|> insert_to(other2, other1)
						}
						TwoTimes(_a, _b) => acc
					}
				},
			)
		},
	)
}

insert_to : Dict(a, Set(a)), a, a -> Dict(a, Set(a)) where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
insert_to = |dict, key, value| {
	dict.update(
		key,
		|old| {
			match old {
				Err(Missing) => Ok(Set.single(value))
				Ok(set) => Ok(set.insert(value))
			}
		},
	)
}

append_to : Dict(a, List(b)), a, b -> Dict(a, List(b)) where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
append_to = |dict, key, value| {
	dict.update(
		key,
		|old| {
			match old {
				Err(Missing) => Ok([value])
				Ok(list) => Ok(list.append(value))
			}
		},
	)
}

find_related_instructions : Instructions, Dict(Str, Set(Str)), Str, Set(Str), Instructions -> Try((Set(Str), Instructions), _)
find_related_instructions = |instructions, index, thing, seen, found| {
	related = index.get(thing)?.to_list()
	related.fold_try(
		(seen, found),
		|(seen_acc, acc), related_thing| {
			if (seen.contains(related_thing)) return Ok((seen_acc, acc))

			new_found = match instructions.get(related_thing) {
				Ok(instr_list) => {
					acc.update(
						related_thing,
						|old| {
							match old {
								Err(Missing) => instr_list |> Ok
								Ok(list) => list.concat(instr_list) |> Ok
							}
						},
					)
				}
				Err(_) => acc
			}
			find_related_instructions(instructions, index, related_thing, seen_acc.insert(related_thing), new_found)
		},
	)
}

add_instructions : Instructions -> Instructions
add_instructions = |instructions| {
	new = instructions.fold(
		Dict.empty(),
		|acc1, thing, rule_list| {
			rule_list.fold(
				acc1,
				|acc2, rule| {
					match rule {
						RelativeTo(other_thing, (x, y)) =>
							append_to(acc2, other_thing, RelativeTo(thing, (x.negate(), y.negate())))

						Between(a, b) => {
							acc2
								|> append_to(a, TwoTimes(b, thing))
								|> append_to(b, TwoTimes(a, thing))
						}
						Position(_pos) => acc2
						TwoTimes(_a, _b) => acc2 # crash "There should be no twotimes, found in ${thing}"
					}
				},
			)
		},
	)

	new.fold(
		instructions,
		|acc, key, list| {
			acc.update(
				key,
				|old| {
					match old {
						Err(Missing) => Ok(list)
						Ok(list2) => Ok(list2.concat(list))
					}
				},
			)
		},
	)
}

look_for : Instructions, Str, Dict(Str, Pos), List(Str) -> Try(Pos, _)
look_for = |instructions, thing, cache, seen| {
	match cache.get(thing) {
		Ok(pos) => return Ok(pos)
		_ => {}
	}

	if (seen.count_if(|e| e == thing) > 1) return Err(Circle(seen))
	new_seen = seen.append(thing)

	instr_list = instructions.get(thing) ?? return Err(NoInstrFor(thing))
	first_ok(
		instr_list,
		|instr| {
			match instr {
				Position(pos) => {
					Ok(pos)
				}
				RelativeTo(other_thing, vec) => {
					other = look_for(instructions, other_thing, cache, new_seen)?
					Ok(add_pos(other, vec))
				}
				Between(a, b) => {
					other1 = look_for(instructions, a, cache, new_seen)?
					other2 = look_for(instructions, b, cache, new_seen)?
					Ok(between(other1, other2))
				}
				TwoTimes(a, b) => {
					other1 = look_for(instructions, a, cache, new_seen)?
					other2 = look_for(instructions, b, cache, new_seen)?
					Ok(two_times(other1, other2))
				}
			}
		},
	).map_err(|_| CanNotFind(thing))
}

first_ok : List(a), (a -> Try(b, _)) -> Try(b, _)
first_ok = |list, fn| {
	match list {
		[first, .. as rest] => fn(first).on_err(
			|_err| {
				first_ok(rest, fn)
			},
		)
		[] => Err(NoElement)
	}
}

add_pos = |(x1, y1), (x2, y2)| (x1 + x2, y1 + y2)

between = |(x1, y1), (x2, y2)| ((x2 - x1) / 2 + x1, (y2 - y1) / 2 + y1)

two_times = |(x1, y1), (x2, y2)| {
	vec_x = (x2 - x1) * 2
	vec_y = (y2 - y1) * 2
	(x1 + vec_x, y1 + vec_y)
}

Pos : (I64, I64)

Instruction : [Position(Pos), Between(Str, Str), RelativeTo(Str, Pos), TwoTimes(Str, Str)]

Instructions : Dict(Str, List(Instruction))

parse_input : Str -> Try(Instructions, _)
parse_input = |input| {
	input
		.split_on("\n")
		.map_try(parse_line)?
		.fold(
			Dict.empty(),
			|acc, (key, value)| {
				acc.update(
					key,
					|old| {
						match old {
							Err(Missing) => Ok([value])
							Ok(old_v) => Ok(old_v.append(value))
						}
					},
				)
			},
		)
		|> Ok
}

parse_line = |line| {
	match line {
		"${a} is at ${x},${y}" => (a, Position((I64.from_str(x)?, I64.from_str(y)?)))
		"${a} is between ${b} and ${c}" => (a, Between(b, c))
		"${a} is ${x},${y} from ${b}" => (a, RelativeTo(b, (number_with_sign(x)?, number_with_sign(y)?)))
		_ => return Err(InvalidInstruction(line))
	}
		|> Ok
}

number_with_sign = |number| {
	match number {
		"+${n}" => I64.from_str(n)
		"-${n}" => I64.from_str(n)?.negate() |> Ok
		_ => Err(InvalidNumber)
	}
}

example_input =
	\\A is at 10606,13707
	\\B is +17,-161 from A
	\\C is -91,+60 from D
	\\E is at 10379,13888
	\\G is +0,-0 from H
	\\SHOVEL is between F and C
	\\F is at 9960,13817
	\\D is between E and B

expect {
	got = part1(example_input)?
	got == "10185,13797"
}

# expect {
# 	got = part2(example_input)?
# 	got == "TODO"
# }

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
