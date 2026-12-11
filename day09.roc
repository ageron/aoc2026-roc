import "data/day09.txt" as data : Str

import StdlibExtra exposing [map_try_with_index]

Conn : [Yes, No, Unknown]

Dir : [Up, Down, Left, Right]

Position : { up : Conn, down : Conn, left : Conn, right : Conn }

Board : List(List(Position))

obstruction : Position
obstruction = { up: No, down: No, left: No, right: No }

parse_position : U8 -> Try(Position, [InvalidPosition])
parse_position = |c| match c {
	'.' => Ok({ up: Unknown, down: Unknown, left: Unknown, right: Unknown })
	'#' => Ok(obstruction)
	'|' => Ok({ up: Yes, down: Yes, left: No, right: No })
	'-' => Ok({ up: No, down: No, left: Yes, right: Yes })
	'F' => Ok({ up: No, down: Yes, left: No, right: Yes })
	'7' => Ok({ up: No, down: Yes, left: Yes, right: No })
	'L' => Ok({ up: Yes, down: No, left: No, right: Yes })
	'J' => Ok({ up: Yes, down: No, left: Yes, right: No })
	_ => Err(InvalidPosition)
}

parse_board : Str -> Try(Board, [InvalidPosition])
parse_board = |str| str
	.trim()
	.split_on("\n")
	.map_try(|row| row.to_utf8().map_try(parse_position))

get_pos : Board, U64, U64 -> Position
get_pos = |board, x, y| (board.get(y) ?? []).get(x) ?? obstruction

set_conn : Board, U64, U64, Dir, Conn -> Board
set_conn = |board, x, y, dir, conn| {
	pos = get_pos(board, x, y)
	new_pos = match dir {
		Up => { ..pos, up: conn }
		Down => { ..pos, down: conn }
		Left => { ..pos, left: conn }
		Right => { ..pos, right: conn }
	}
	row = board.get(y) ?? []
	new_row = row.set(x, new_pos) ?? row
	board.set(y, new_row) ?? board
}

neighbor_conn : Board, U64, U64, Dir -> Conn
neighbor_conn = |board, x, y, dir| match dir {
	Left => if (x == 0) No else get_pos(board, x - 1, y).right
	Up => if (y == 0) No else get_pos(board, x, y - 1).down
	Right => get_pos(board, x + 1, y).left
	Down => get_pos(board, x, y + 1).up
}

check_edge : Board, U64, U64, Conn, Dir -> Try(Conn, [Contradiction])
check_edge = |board, x, y, conn, dir| match (conn, neighbor_conn(board, x, y, dir)) {
	(Yes, No) | (No, Yes) => Err(Contradiction)
	(Unknown, other) => Ok(other)
	(known, _) => Ok(known)
}

count : Position, Conn -> U64
count = |pos, val| [pos.up, pos.down, pos.left, pos.right].count_if(|p| p == val)

replace_unknown : Position, Conn -> Position
replace_unknown = |pos, to| {
	rep = |v| if (v == Unknown) to else v
	{ up: rep(pos.up), down: rep(pos.down), left: rep(pos.left), right: rep(pos.right) }
}

resolve_cell : Board, U64, U64, Position -> Try(Position, [Contradiction])
resolve_cell = |board, x, y, pos| {
	up = check_edge(board, x, y, pos.up, Up)?
	down = check_edge(board, x, y, pos.down, Down)?
	left = check_edge(board, x, y, pos.left, Left)?
	right = check_edge(board, x, y, pos.right, Right)?
	updated = { up, down, left, right }

	if pos == obstruction {
		Ok(updated)
	} else {
		yes_count = count(updated, Yes)
		no_count = count(updated, No)
		if yes_count > 2 or no_count > 2 {
			Err(Contradiction)
		} else if no_count == 2 {
			Ok(replace_unknown(updated, Yes))
		} else if yes_count == 2 {
			Ok(replace_unknown(updated, No))
		} else {
			Ok(updated)
		}
	}
}

complete_partially : Board -> Try(Board, [Contradiction])
complete_partially = |board| {
	new_board = board
		|> map_try_with_index(
			|row, y| row
				|> map_try_with_index(|pos, x| resolve_cell(board, x, y, pos)),
		)?

	if (new_board == board) Ok(new_board) else complete_partially(new_board)
}

step_dir : U64, U64, Dir -> (U64, U64)
step_dir = |x, y, dir| match dir {
	Up => (x, y - 1)
	Down => (x, y + 1)
	Left => (x - 1, y)
	Right => (x + 1, y)
}

opposite : Dir -> Dir
opposite = |dir| match dir {
	Up => Down
	Down => Up
	Left => Right
	Right => Left
}

next_yes_dir : Position, Dir -> Try(Dir, [OpenEnd])
next_yes_dir = |pos, came_from| {
	if (came_from != Up and pos.up == Yes) Ok(Up)
	else if (came_from != Down and pos.down == Yes) Ok(Down)
	else if (came_from != Left and pos.left == Yes) Ok(Left)
	else if (came_from != Right and pos.right == Yes) Ok(Right)
	else Err(OpenEnd)
}

trace_loop : Board, U64, U64, U64, U64, Dir, U64, U64 -> Try({}, [Contradiction])
trace_loop = |board, sx, sy, x, y, came_from, steps, total_cells| {
	if x == sx and y == sy {
		if (steps < total_cells) Err(Contradiction) else Ok({})
	} else if y < sy or (y == sy and x < sx) {
		Ok({}) # Not the top-left cell of this loop, so another F-corner will check it
	} else {
		match next_yes_dir(get_pos(board, x, y), came_from) {
			Err(OpenEnd) => Ok({})
			Ok(dir) => {
				(nx, ny) = step_dir(x, y, dir)
				trace_loop(board, sx, sy, nx, ny, opposite(dir), steps + 1, total_cells)
			}
		}
	}
}

check_loops : Board, U64 -> Try({}, [Contradiction])
check_loops = |board, total_cells| {
	_ = board
		|> map_try_with_index(
			|row, y|
				row
					|> map_try_with_index(
						|pos, x|
							if pos.down == Yes and pos.right == Yes {
								trace_loop(board, x, y, x + 1, y, Left, 1, total_cells)
							} else {
								Ok({})
							},
					),
		)?
	Ok({})
}

first_unknown_dir : Position -> Try(Dir, [None])
first_unknown_dir = |pos| {
	if (pos.up == Unknown) Ok(Up)
	else if (pos.down == Unknown) Ok(Down)
	else if (pos.left == Unknown) Ok(Left)
	else if (pos.right == Unknown) Ok(Right)
	else Err(None)
}

find_best_unknown : Board -> Try({ x : U64, y : U64, dir : Dir }, [AllDone])
find_best_unknown = |board| {
	best = board.fold_with_index(
		Err(AllDone),
		|acc, row, y|
			row.fold_with_index(
				acc,
				|inner_acc, pos, x| {
					unknowns = count(pos, Unknown)
					if unknowns == 0 {
						inner_acc
					} else {
						match first_unknown_dir(pos) {
							Err(None) => inner_acc
							Ok(dir) => match inner_acc {
								Err(AllDone) => Ok({ unknowns, x, y, dir })
								Ok(prev) => if (unknowns < prev.unknowns) Ok({ unknowns, x, y, dir }) else inner_acc
							}
						}
					}
				},
			),
	)
	match best {
		Err(AllDone) => Err(AllDone)
		Ok({ unknowns: _, x, y, dir }) => Ok({ x, y, dir })
	}
}

complete_fully : Board, U64 -> Try(Board, [Contradiction])
complete_fully = |board, total_cells| {
	propagated = complete_partially(board)?
	check_loops(propagated, total_cells)?

	match find_best_unknown(propagated) {
		Err(AllDone) => Ok(propagated)
		Ok({ x, y, dir }) => {
			match set_conn(propagated, x, y, dir, Yes) |> complete_fully(total_cells) {
				Ok(solved) => Ok(solved)
				Err(Contradiction) => set_conn(propagated, x, y, dir, No) |> complete_fully(total_cells)
			}
		}
	}
}

score : Board -> U64
score = |board| board.map_with_index(
			|row, y| row.map_with_index(
				|pos, x| {
					base_print_time = match (pos.up, pos.down, pos.left, pos.right) {
						(Yes, Yes, No, No) => 2
						(No, No, Yes, Yes) => 3
						(No, Yes, No, Yes) => 5
						(No, Yes, Yes, No) => 7
						(Yes, No, No, Yes) => 11
						(Yes, No, Yes, No) => 13
						_ => 0
					}
					base_print_time * (x * 1000 + y + 1)
				},
			)
			.sum(),
	)
	.sum()

Ok(mainboard) = parse_board(data)

Ok(partially_completed_board) = complete_partially(mainboard)

Ok(fully_completed_board) = {
	total_cells = mainboard.map(|row| row.count_if(|p| p != obstruction)).sum()
	complete_fully(partially_completed_board, total_cells)
}

answer1 = score(partially_completed_board)

answer2 = score(fully_completed_board)

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
