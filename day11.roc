import "data/day11.txt" as data : Str

Command : [Add(I64), Sub(I64)]

Condition : [NoCondition, Condition({ limit : I64, dir : [Up, Down] })]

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
		"< ${y}" => Condition({ limit: I64.from_str(y)?, dir: Down })
		"> ${y}" => Condition({ limit: I64.from_str(y)? + 1, dir: Up })
		_ => return Err(InvalidInstruction)
	}
	Ok((command, condition))
}

eval_condition : Condition, I64 -> Bool
eval_condition = |condition, acc| {
	match condition {
		NoCondition => True
		Condition({ limit, dir }) => match dir {
			Down => acc < limit
			Up => acc >= limit
		}
	}
}

run_program : List(Instruction), I64 -> I64
run_program = |instructions, acc_init| {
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

answer1 = run_program(program, 2026)

inf = I64.highest

Bucket := { min : I64, max : I64, count : U64 }.{
	default : Bucket
	default = { min: -inf, max: inf, count: 1 }

	negate : Bucket -> Bucket
	negate = |bucket| { ..bucket, min: -bucket.max, max: -bucket.min }

	add : Bucket, I64 -> Bucket
	add = |bucket, x| {
		min = if (bucket.min == -inf) -inf else bucket.min + x
		max = if (bucket.max == inf) inf else bucket.max + x
		{ ..bucket, min, max }
	}

	apply_command : Bucket, Command -> Bucket
	apply_command = |bucket, command| {
		match command {
			Add(x) => bucket.add(x)
			Sub(x) => (-bucket).add(x)
		}
	}

	split_at : Bucket, I64 -> (Bucket, Bucket)
	split_at = |bucket, limit| {
		({ ..bucket, max: limit - 1 }, { ..bucket, min: limit })
	}

	apply_instruction : Bucket, Instruction -> List(Bucket)
	apply_instruction = |bucket, inst| {
		match inst {
			(command, NoCondition) => [bucket.apply_command(command)]
			(command, Condition({ limit, dir })) => {
				if bucket.min < limit and limit <= bucket.max {
					(lower, upper) = bucket.split_at(limit)
					lower2 = if (dir == Down) lower.apply_command(command) else lower
					upper2 = if (dir == Up) upper.apply_command(command) else upper
					[lower2, upper2]
				} else {
					if (dir == Up and bucket.min >= limit) or (dir == Down and bucket.max < limit) {
						[bucket.apply_command(command)]
					} else {
						[bucket]
					}
				}
			}
		}
	}

	cleanup : List(Bucket) -> List(Bucket)
	cleanup = |messy_buckets| {
		thresholds = messy_buckets
			.join_map(|bucket| [bucket.min, if (bucket.max == inf) inf else bucket.max + 1])
			|> Set.from_list
			.to_list()
			.sort()
		thresholds
			.map2(
				thresholds.drop_first(1),
				|min, max| {
					max2 = if (max == inf) max else max - 1
					count = messy_buckets
						.keep_if(|bucket| bucket.min <= min and bucket.max >= max2)
						.map(|bucket| bucket.count)
						.sum()
					{ min, max: max2, count }
				},
			)
	}
}

count_possible_inputs : List(Instruction), I64 -> U64
count_possible_inputs = |instructions, target_output| {
	instructions
		.fold(
			[Bucket.default],
			|buckets, inst| {
				messy_buckets = buckets.join_map(|bucket| bucket.apply_instruction(inst))
				messy_buckets |> Bucket.cleanup
			},
		)
		.keep_if(|bucket| bucket.min <= target_output and target_output <= bucket.max)
		.map(|bucket| bucket.count)
		.first() ?? 0
}

Ok(program) = data
	.trim()
	.split_on("\n")
	.map_try(parse_instruction)

answer2 = count_possible_inputs(program, 2026)

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
