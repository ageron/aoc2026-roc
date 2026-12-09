import "data/day08.txt" as data : Str

parse_config = |config_str| {
	match config_str.trim() {
		"Seed: ${seed}\nPassword start: ${pwd_start}\nPassword length: ${pwd_length}" => {
			Ok({ seed: seed.to_utf8(), pwd_start: U64.from_str(pwd_start)?, pwd_length: U64.from_str(pwd_length)? })
		}
		_ => Err(InvalidConfig)
	}
}

Ok(config) = parse_config(data)

sqrt_u64 : U64 -> U64
sqrt_u64 = |n| {
	n.to_dec().sqrt().floor_to_u64_try() ?? crash "Unreachable: sqrt(u64) is always in range for u64"
}

find_step : U64, U64 -> U64
find_step = |index, seed_length| {
	if (index < seed_length) return 0
	(1 + sqrt_u64(1 + 8 * (index - seed_length))) // 2 # quadratic solution
}

char_at : List(U8), U64 -> U8
char_at = |seed, index| {
	len = seed.len()
	if (index < len) return seed.get(index) ?? crash "Unreachable: seed is never empty"
	step = find_step(index, len)
	start_index = len + (step - 1) * step // 2
	next_index = 2 * (step - 1) - (index - start_index)
	char_at(seed, next_index)
}

generate_password : { seed : List(U8), pwd_start : U64, pwd_length : U64 } -> List(U8)
generate_password = |{ seed, pwd_start, pwd_length }| {
	(pwd_start..<pwd_start + pwd_length)
		.iter()
		|> List.from_iter
		.map(|index| char_at(seed, index - 1))
}

Ok(answer1) = generate_password(config) |> Str.from_utf8

config2 = { ..config, pwd_start: config.pwd_start + 100000000000000 }

Ok(answer2) = generate_password(config2) |> Str.from_utf8

main! = |_args| {
	echo!("${answer1}\n")
	echo!("${answer2}\n")
	Ok({})
}
