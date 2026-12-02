import "data/day02.txt" as data : Str

str_to_values : Str -> Try(List(U64), [InvalidColor])
str_to_values = |colors| colors
	.trim()
	.to_utf8()
	.map_try(
		|char| match char {
			'o' => Ok(0)
			'y' => Ok(1)
			'g' => Ok(2)
			'b' => Ok(3)
			'v' => Ok(4)
			'r' => Ok(5)
			_ => Err(InvalidColor)
		},
	)

Ok(program) = str_to_values(data)

total_distance : List(U64) -> U64
total_distance = |prog| {
	var $position = 0
	var $current_color = 5
	for target_color in prog {
		$position = $position + (5 + target_color - $current_color) % 6 + 1
		$current_color = target_color
	}
	$position
}

answer1 = total_distance(program)

answer2 = total_distance(program.sort_reversed())

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}

expect total_distance(str_to_values("roygbv")?) == 11
expect total_distance(str_to_values("vbgyor")?) == 30
expect total_distance(str_to_values("vvvvvv")?) == 35
