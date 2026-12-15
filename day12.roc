import "data/day12.txt" as data : Str

Grid : List(List(U8))

Rooms : Dict(U8, { recursive : Grid, mundane : Grid })

Side : [N, S, W, E]

Dists : Dict((Side, Side), U64)

RoomDists : Dict(U8, Dists)

CellKind : [Open, Sub(Side)]

State : (U64, U64, CellKind)

to_grid : Str -> Grid
to_grid = |str| str.split_on("\n").map(Str.to_utf8)

parse_rooms : Str -> Try(Rooms, _)
parse_rooms = |str| str
	.trim()
	.split_on("\n\n\n")
	.map_try(
		|room_str| match room_str {
			"Room \"${id_str}\":\n\n${recursive_str}\n\n${mundane_str}" => {
				id = id_str.to_utf8().first()?
				Ok((id, { recursive: to_grid(recursive_str), mundane: to_grid(mundane_str) }))
			}
			_ => Err(InvalidFormat)
		},
	)?
	|> Dict.from_list
	|> Ok

Ok(all_rooms) = parse_rooms(data)

Ok(room_T) = all_rooms.get('T')

room_size = room_T.mundane.len()

wall_center = room_size // 2

door_coord : Side -> (U64, U64)
door_coord = |side| match side {
	N => (0, wall_center)
	S => (room_size - 1, wall_center)
	W => (wall_center, 0)
	E => (wall_center, room_size - 1)
}

opposite : Side -> Side
opposite = |side| match side {
	N => S
	S => N
	W => E
	E => W
}

grid_get : Grid, U64, U64 -> Try(U8, [OutOfBounds])
grid_get = |grid, r, c| grid.get(r)?.get(c)

neighbors : U64, U64 -> List((U64, U64, Side))
neighbors = |r, c| {
	var $acc = []
	if r > 0 {
		$acc = $acc.append((r - 1, c, N))
	}
	if r < room_size - 1 {
		$acc = $acc.append((r + 1, c, S))
	}
	if c > 0 {
		$acc = $acc.append((r, c - 1, W))
	}
	if c < room_size - 1 {
		$acc = $acc.append((r, c + 1, E))
	}
	$acc
}

sub_room_cost : RoomDists, U8, Side, Side -> Try(U64, [KeyNotFound])
sub_room_cost = |prev_dists, cell, entry, exit|
	if (entry == exit) Ok(0)
	else prev_dists.get(cell)?.get((entry, exit))

step_edge : Grid, RoomDists, U8, CellKind, U64, (U64, U64, Side) -> Try((State, U64), _)
step_edge = |grid, prev_dists, cell, kind, cost, (nr, nc, dir)| {
	next_cell = grid_get(grid, nr, nc)?
	if next_cell == '#' {
		Err(Wall)
	} else {
		inner = match kind {
			Open => 0
			Sub(entry) => sub_room_cost(prev_dists, cell, entry, dir)?
		}
		next_kind = if (next_cell == '.') Open else Sub(opposite(dir))
		Ok(((nr, nc, next_kind), cost + inner + 1))
	}
}

dijkstra_from : Grid, RoomDists, Side -> Dict(State, U64)
dijkstra_from = |grid, prev_dists, start_side| {
	(sr, sc) = door_coord(start_side)
	start_kind = match grid_get(grid, sr, sc) {
		Ok('.') => Ok(Open)
		Ok('#') => Err(Wall)
		Ok(_) => Ok(Sub(start_side))
		Err(e) => Err(e)
	}

	search = |open, visited| {
		best = open.fold(
			Err(Empty),
			|acc, state, cost| match acc {
				Ok((_, best_cost)) => if (best_cost <= cost) acc else Ok((state, cost))
				Err(Empty) => Ok((state, cost))
			},
		)

		match best {
			Err(Empty) => visited
			Ok((state, cost)) => {
				(r, c, kind) = state
				cell = grid_get(grid, r, c) ?? '#'

				relax = |acc, neighbor| {
					match step_edge(grid, prev_dists, cell, kind, cost, neighbor) {
						Ok((next_state, next_cost)) =>
							if visited.contains(next_state) {
								acc
							} else {
								match acc.get(next_state) {
									Ok(old) =>
										if old <= next_cost {
											acc
										} else {
											acc.insert(next_state, next_cost)
										}
									Err(_) => acc.insert(next_state, next_cost)
								}
							}
						Err(_) => acc
					}
				}

				next_open = neighbors(r, c).fold(open.remove(state), relax)
				search(next_open, visited.insert(state, cost))
			}
		}
	}

	match start_kind {
		Ok(kind) => search(Dict.single((sr, sc, kind), 0), Dict.empty())
		Err(_) => Dict.empty()
	}
}

exit_dist : Grid, RoomDists, Dict(State, U64), Side -> Try(U64, [Unreachable])
exit_dist = |grid, prev_dists, visited, end_side| {
	(er, ec) = door_coord(end_side)
	match grid_get(grid, er, ec) {
		Ok('.') => visited.get((er, ec, Open)).map_err(|_| Unreachable)
		Ok('#') => Err(Unreachable)
		Ok(end_cell) =>
			[N, S, W, E]
				.keep_oks(
					|entry| {
						arrived = visited.get((er, ec, Sub(entry)))?
						crossing = sub_room_cost(prev_dists, end_cell, entry, end_side)?
						Ok(arrived + crossing)
					},
				)
				.min()
				.map_err(|_| Unreachable)
		Err(_) => Err(Unreachable)
	}
}

room_dists : Grid, RoomDists -> Dists
room_dists = |grid, prev_dists|
	[(N, [S, W, E]), (S, [W, E]), (W, [E])].fold(
		Dict.empty(),
		|acc, (start_side, end_sides)| {
			visited = dijkstra_from(grid, prev_dists, start_side)
			end_sides.fold(
				acc,
				|dists, end_side| {
					match exit_dist(grid, prev_dists, visited, end_side) {
						Ok(cost) =>
							dists
								.insert((start_side, end_side), cost)
								.insert((end_side, start_side), cost)
						Err(_) => dists
					}
				},
			)
		},
	)

compute_level : Rooms, U64 -> RoomDists
compute_level = |rooms, target_depth| {
	level_0 = rooms.map(|_, room| room_dists(room.mundane, Dict.empty()))

	step = |depth, current|
		if depth == target_depth {
			current
		} else {
			next = rooms.map(|_, room| room_dists(room.recursive, current))
			step(depth + 1, next)
		}

	step(0, level_0)
}

final_dists = compute_level(all_rooms, 9)

Ok(room_T_dists) = final_dists.get('T')

Ok(answer) = room_T_dists.get((W, E))

main! = |_args| {
	echo!("${answer.to_str()}\n")
	Ok({})
}
