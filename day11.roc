# import "data/day11.txt" as data : Str

data =
	\\acc = acc + 48 if acc < 460
	\\acc = 1538 - acc
	\\acc = 2109 - acc if acc > 1055
	\\acc = acc + 513
	\\acc = acc + -8 if acc > 1554
	\\acc = 3937 - acc
	\\acc = 4773 - acc if acc > 2385
	\\acc = acc + 1 if acc > 2380
	\\acc = 4765 - acc if acc < 2382
	\\acc = acc + -1 if acc < 2384
	\\acc = 4769 - acc if acc < 2385
	\\acc = acc + -359

Command : [Add(I64), Sub(I64)]

Condition : [NoCondition, GreaterThan(I64), LessThan(I64)]

Instruction : (Command, Condition)

parse_instruction : Str -> Try(Instruction, [InvalidInstruction, BadNumStr])
parse_instruction = |str| {
	(cmd, cond) = match str.split_on(" if acc ") {
		[a] => (a, "")
		[a, b] => (a, b)
		_ => return Err(InvalidInstruction)
	}
	command = match cmd {
		"acc = acc + ${x}" => Add(I64.from_str(x)?)
		"acc = ${x} - acc" => Sub(I64.from_str(x)?)
		_ => return Err(InvalidInstruction)
	}
	condition = match cond {
		"" => NoCondition
		"< ${x}" => LessThan(I64.from_str(x)?)
		"> ${x}" => GreaterThan(I64.from_str(x)?)
		_ => return Err(InvalidInstruction)
	}
	Ok((command, condition))
}

eval_condition : Condition, I64 -> Bool
eval_condition = |condition, acc| {
	match condition {
		NoCondition => True
		LessThan(x) => acc < x
		GreaterThan(x) => acc > x
	}
}

evaluate : List(Instruction), I64 -> I64
evaluate = |instructions, acc_init| {
	instructions.fold(
		acc_init,
		|acc, (command, condition)| {
			if eval_condition(condition, acc) {
				match command {
					Add(x) => acc + x
					Sub(x) => x - acc
				}
			} else {
				acc
			}
		},
	)
}

possible_inputs : List(Instruction), I64 -> Set(I64)
possible_inputs = |instructions, desired_output| {
	instructions
		.rev()
		.fold(
			Set.single(desired_output),
			|next_accs, (command, condition)| {
				next_accs.join_map(
					|next_acc| {
						prev_acc_if_cond = match command {
							Add(x) => next_acc - x
							Sub(x) => x - next_acc
						}
						previous_accs = if eval_condition(condition, prev_acc_if_cond) {
							Set.single(prev_acc_if_cond)
						} else {
							Set.empty()
						}
						if eval_condition(condition, next_acc) {
							previous_accs
						} else {
							previous_accs.insert(next_acc)
						}
					},
				)
			},
		)
}

main! = |_args| {
	program = data
		.trim()
		.split_on("\n")
		.map_try(parse_instruction)?

	answer1 = evaluate(program, 2026)
	answer2 = possible_inputs(program, 2026).len()

	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
