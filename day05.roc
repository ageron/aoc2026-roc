import "data/day05.txt" as data : Str

Button : [Digit(U64), Mul(U64), Div(U64), Swap(U64, U64), Oct, Bksp]

parse_button : Str -> Try(Button, [InvalidButton])
parse_button = |str| {
	char_to_u64 = |c| (c - '0').to_u64()
	match str.to_utf8() {
		['[', '*', a, ']'] => Ok(Mul(char_to_u64(a)))
		['[', '/', a, ']'] => Ok(Div(char_to_u64(a)))
		['[', a, '-', '>', b, ']'] => Ok(Swap(char_to_u64(a), char_to_u64(b)))
		['[', a, ']'] => Ok(Digit(char_to_u64(a)))
		['[', 'o', 'c', 't', ']'] => Ok(Oct)
		['[', 'b', 'k', 's', 'p', ']'] => Ok(Bksp)
		_ => Err(InvalidButton)
	}
}

Ok(buttons) = data
	.trim()
	.split_on(" ")
	.map_try(parse_button)

apply_button = |num, button| {
	result = match button {
		Digit(a) => num * 10 + a
		Mul(a) => num * a
		Div(a) => num // a
		Swap(a, b) => num |> swap(a, b)
		Oct => num |> oct(0, 1)
		Bksp => num // 10
	}
	if (result < 10000) result else num
}

swap = |num, a, b| {
	if (num == 0) return if (a == 0) b else 0
	c = num % 10
	10 * (if (num > 9) swap(num // 10, a, b) else 0) + if (c == a) b else c
}

oct = |remaining, result, pow| {
	if (remaining == 0) return result
	oct(remaining // 8, result + (remaining % 8) * pow, pow * 10)
}

reachable = |max_level| {
	bfs = |frontier, visited, remaining_steps| {
		if (remaining_steps == 0 or frontier.is_empty()) return visited

		neighbors = frontier.to_list().join_map(
			|current| {
				buttons.map(|button| apply_button(current, button))
			},
		)
		next_frontier = Set.from_list(neighbors).difference(visited)

		bfs(next_frontier, visited.union(next_frontier), remaining_steps - 1)
	}

	initial = Set.single(0)
	bfs(initial, initial, max_level)
}

answer1 = reachable(3).iter().sum()

answer2 = reachable(10_000).iter().sum()

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
