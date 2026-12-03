import "data/day03.txt" as data : Str

forest = data
	.trim()
	.split_on("\n")
	.map(|line| line.to_utf8().map(|c| if (c == '#') Tree else Ground))

forest_height = forest.len()

Ok(forest_width) = forest.map(|row| row.len()).max()

cell = |x, y| (forest.get(y) ?? []).get(x) ?? Ground

count_squares = |constraint| {
	var $count = 0.U64
	for y in 0..<(forest_height - 1) {
		for x in 0..<(forest_width - 1) {
			if cell(x, y) == Tree {
				for dx in 1..<(forest_width - x) {
					max_dy = match constraint {
						SquaresMustBeGridAligned => 0
						SquaresMayBeRotated => (forest_height - y - 1).min(x)
					}
					for dy in (0..=max_dy) {
						if cell(x + dx, y + dy) == Tree
							and cell(x + dx - dy, y + dy + dx) == Tree
							and cell(x - dy, y + dx) == Tree {
							$count = $count + 1
						}
					}
				}
			}
		}
	}
	$count
}

answer1 = count_squares(SquaresMustBeGridAligned)

answer2 = count_squares(SquaresMayBeRotated)

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
