app [main!] { parser: "https://github.com/lukewilliamboswell/roc-parser/releases/download/7.0.0/AQYo9jyEyvvZDqbburZzjF2v1H2Ei1PSsipXYeQypWyh.tar.zst" }

import parser.Parser
import "day05.input" as puzzle_input : Str

Button : [ButtonA(U64), ButtonTimesA(U64), ButtonDivA(U64), ButtonA2B(U64, U64), ButtonOct, ButtonBKSP]

part1 : Str -> Try(Str, _)
part1 = |input| {
	input
		|> parse_input()?
		|> all_3_combinations
		.to_str()
		|> Ok
}

all_3_combinations : List(Button) -> U64
all_3_combinations = |button_list| {
	(0.U64).range_exclusive_to(button_list.len().pow(3))
		.iter()
		.fold(
			Set.empty(),
			|set, combinator| {
				result = buttons_from_combinator_3(button_list, combinator)
					.fold(0, apply_button)
				set.insert(result)
			},
		)
		|> Set.fold(0, U64.plus)
}

buttons_from_combinator_3 = |button_list, combinator| {
	base = button_list.len()
	(0..<3)
		.iter()
		.fold(
			List.with_capacity(3),
			|list, n| {
				digit = (combinator / base.pow(n)) % base
				button = button_list.get(digit) ?? crash "impossible"
				list.append(button)
			},
		)
}

apply_button : U64, Button -> U64
apply_button = |n, button| {
	match button {
		ButtonA(a) => n * 10 + a
		ButtonTimesA(a) => n * a
		ButtonDivA(a) => n / a
		ButtonA2B(a, b) => a2b(n, a, b)
		ButtonOct => oct(n)
		ButtonBKSP => n / 10
	}
}

part2 : Str -> Try(Str, _)
part2 = |input| {
	input
		|> parse_input()?
		|> all_combinations
		.to_str()
		|> Ok
}

all_combinations : List(Button) -> U64
all_combinations = |button_list| {
	all_combinations_helper(button_list, Set.with_capacity(10000), Set.single(0))
}

all_combinations_helper : List(Button), Set(U64), Set(U64) -> U64
all_combinations_helper = |button_list, all_found_values, last_found_values| {
	new_values =
		last_found_values.fold(
			Set.with_capacity(last_found_values.len() * button_list.len()),
			|acc1, n| {
				button_list.fold(
					acc1,
					|acc2, button| {
						acc2.insert(apply_button_max4digits(n, button))
					},
				)
			},
		)
			.difference(all_found_values)

	if new_values.len() == 0 {
		return all_found_values.fold(0, U64.plus)
	}
	all_combinations_helper(button_list, all_found_values.union(new_values), new_values)
}

apply_button_max4digits : U64, Button -> U64
apply_button_max4digits = |number, button| {
	new_value = match button {
		ButtonA(a) => number * 10 + a
		ButtonTimesA(a) => number * a
		ButtonDivA(a) => number / a
		ButtonA2B(a, b) => a2b(number, a, b)
		ButtonOct => oct(number)
		ButtonBKSP => number / 10
	}

	if (new_value > 9999) number else new_value
}

expect {
	buttons = parse_input("[9][oct][/2]")?
	got = buttons.fold(0, apply_button)
	got == 5
}

expect {
	buttons = parse_input("[9][oct][bksp]")?
	got = buttons.fold(0, apply_button)
	got == 1
}

a2b : U64, U64, U64 -> U64
a2b = |number, a, b| {
	var $number = number
	var $result = 0
	var $i = 0

	if (number == 0 and a == 0) return b

	while $number > 0 {
		digit = $number % 10
		new_digit = if (digit == a) b else digit
		$result = $result + new_digit * (10.U64).pow($i)
		$number = $number / 10
		$i = $i + 1
	}

	$result
}

expect a2b(101, 1, 8) == 808
expect a2b(0, 0, 8) == 8

oct : U64 -> U64
oct = |number| {
	var $number = number
	var $result = 0
	var $i = 0

	while $number > 0 {
		$result = $result + ($number % 8) * (10.U64).pow($i)
		$number = $number / 8
		$i = $i + 1
	}

	$result
}

expect oct(123) == 173
expect oct(173) == 255

parse_input : Str -> Try(List(Button), _)
parse_input = |input| {
	input_parser.parse_str(input)
}

input_parser : Parser(List(U8), List(Button), _)
input_parser =
	Parser.one_of([
		parser_button_a,
		parser_button_times_a,
		parser_button_div_a,
		parser_button_a2b,
		parser_button_oct,
		parser_button_bksp,
	])
		.many()

parser_button_a =
	Parser.const(|n| ButtonA(n))
		.skip(Parser.Utf8.codeunit('['))
		.keep(Parser.Utf8.digit({}))
		.skip(Parser.Utf8.codeunit(']'))
		.skip(Parser.maybe(parser_whitespace))

parser_button_times_a =
	Parser.const(|n| ButtonTimesA(n))
		.skip(Parser.Utf8.codeunit('['))
		.skip(Parser.Utf8.codeunit('*'))
		.keep(Parser.Utf8.digit({}))
		.skip(Parser.Utf8.codeunit(']'))
		.skip(Parser.maybe(parser_whitespace))

parser_button_div_a =
	Parser.const(|n| ButtonDivA(n))
		.skip(Parser.Utf8.codeunit('['))
		.skip(Parser.Utf8.codeunit('/'))
		.keep(Parser.Utf8.digit({}))
		.skip(Parser.Utf8.codeunit(']'))
		.skip(Parser.maybe(parser_whitespace))

parser_button_a2b =
	Parser.const(|a| |b| ButtonA2B(a, b))
		.skip(Parser.Utf8.codeunit('['))
		.keep(Parser.Utf8.digit({}))
		.skip(Parser.Utf8.string("->"))
		.keep(Parser.Utf8.digit({}))
		.skip(Parser.Utf8.codeunit(']'))
		.skip(Parser.maybe(parser_whitespace))

parser_button_oct =
	Parser.const(ButtonOct)
		.skip(Parser.Utf8.codeunit('['))
		.skip(Parser.Utf8.string("oct"))
		.skip(Parser.Utf8.codeunit(']'))
		.skip(Parser.maybe(parser_whitespace))

parser_button_bksp =
	Parser.const(ButtonBKSP)
		.skip(Parser.Utf8.codeunit('['))
		.skip(Parser.Utf8.string("bksp"))
		.skip(Parser.Utf8.codeunit(']'))
		.skip(Parser.maybe(parser_whitespace))

parser_whitespace =
	Parser.one_of([
		Parser.Utf8.codeunit(' '),
		Parser.Utf8.codeunit('\n'),
	]).many()

example_input =
	\\[9] [*9] [/2] [1->9] [oct] [bksp]

expect {
	got = part1(example_input)?
	got == "4268"
}

expect {
	got = part2(example_input)?
	got == "35332647"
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
