import "data/day10.txt" as data : Str

Pos : { x : U64, y : U64 }

Grid : List(List([Path, TimeCrystal]))

Region : { grid : Grid, robots : List(Pos), shelters : List(Pos) }

parse_region : Str -> Region
parse_region = |str| str
	.split_on("\n")
	.fold_with_index(
		{ grid: [], robots: [], shelters: [] },
		|state, line, y| {
			next_state = line
				.to_utf8()
				.fold_with_index(
					{ grid: state.grid, robots: state.robots, shelters: state.shelters, row: [] },
					|state2, char, x| {
						robots = if (char == '@') state2.robots.append({ x, y }) else state2.robots
						shelters = if (char == 'S') state2.shelters.append({ x, y }) else state2.shelters
						row = state2.row.append(if (char == '#') TimeCrystal else Path)
						{ ..state2, robots, shelters, row }
					},
				)
			grid = next_state.grid.append(next_state.row)
			{ grid, robots: next_state.robots, shelters: next_state.shelters }
		},
	)

all_regions = data
	.trim()
	.split_on("\n\n")
	.map(parse_region)

is_path : Grid, Pos -> Bool
is_path = |grid, { x, y }| (grid.get(y) ?? []).get(x) == Ok(Path)

move = |grid, { x, y }, dir| {
	pos = match dir {
		Up => if (y > 0) { x, y: y - 1 } else return { x, y }
		Down => { x, y: y + 1 }
		Left => if (x > 0) { x: x - 1, y } else return { x, y }
		Right => { x: x + 1, y }
	}
	if (is_path(grid, pos)) pos else { x, y }
}

neighbors1 : Grid, Pos -> List(Pos)
neighbors1 = |grid, pos|
	[Up, Down, Left, Right]
		.map(|dir| move(grid, pos, dir))
		.keep_if(|p| p != pos)

distances_from : Grid, Pos -> Dict(Pos, U64)
distances_from = |grid, start| {
	search = |frontier, dist, acc| {
		if (frontier.is_empty()) return acc
		(next, next_acc) = frontier.fold(([], acc), |st, pos|
			neighbors1(grid, pos).fold(st, |(f, d), nxt|
				if (d.contains(nxt)) (f, d) else (f.append(nxt), d.insert(nxt, dist))))
		search(next, dist + 1, next_acc)
	}
	search([start], 1, Dict.single(start, 0))
}

a.Hashable : where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]

min_distance : Grid, a, a, (Grid, a -> List(a)), (a, a -> U64) -> Try(U64, [Unreachable]) where [a.Hashable]
min_distance = |grid, start, goal, neighbors, heuristic| {
	search = |open, visited, min_f| {
		if (open.is_empty()) return Err(Unreachable)
		match open.get(min_f) {
			Err(_) => search(open, visited, min_f + 1)
			Ok(bucket) => match bucket.last() {
				Err(_) => search(open.remove(min_f), visited, min_f)
				Ok((g, curr)) => {
					rest = bucket.drop_last(1)
					open_popped = if (rest.is_empty()) open.remove(min_f) else open.insert(min_f, rest)

					if curr == goal {
						Ok(g)
					} else if visited.contains(curr) {
						search(open_popped, visited, min_f)
					} else {
						next_open = neighbors(grid, curr).fold(
							open_popped,
							|acc, next|
								if visited.contains(next) {
									acc
								} else {
									ng = g + 1
									nf = ng + heuristic(next, goal)
									existing = acc.get(nf) ?? []
									acc.insert(nf, existing.append((ng, next)))
								},
						)
						search(next_open, visited.insert(curr), min_f)
					}
				}
			}
		}
	}

	f0 = heuristic(start, goal)
	search(Dict.single(f0, [(0, start)]), Set.empty(), f0)
}

Target : { shelter_pos : Pos, distance : U64, dists : Dict(Pos, U64) }

choose_targets : Region -> Try(List(Target), _)
choose_targets = |region| {
	shelter_dists = region.shelters.map(
		|shelter_pos| {
			shelter_pos,
			dists: distances_from(region.grid, shelter_pos),
		},
	)
	region.robots.map_try(
		|robot_pos|
			shelter_dists
				.keep_oks(
					|{ shelter_pos, dists }| {
						distance = dists.get(robot_pos)?
						Ok({ shelter_pos, distance, dists })
					},
				)
				.first(),
	)
}

Ok(all_target_distances) = all_regions.map_try(choose_targets)

answer1 = all_target_distances
	.map(|region_targets| region_targets.map(|t| t.distance).sum())
	.fold(1, U64.times)

neighbors2 : Grid, List(Pos) -> List(List(Pos))
neighbors2 = |grid, multipos| {
	[Up, Down, Left, Right]
		.map(|dir| multipos.map(|robot_pos| move(grid, robot_pos, dir)))
		.keep_if(|mp| mp != multipos)
}

multi_min_distance : Region, List(Target) -> Try(U64, _)
multi_min_distance = |region, targets_| {
	goal = targets_.map(|t| t.shelter_pos)
	heuristic = |robots, _| robots.map2(targets_, |pos, t| t.dists.get(pos) ?? 0).max() ?? 0
	min_distance(region.grid, region.robots, goal, neighbors2, heuristic)
}

solve2 = |regions, targets_| regions
	.map2(targets_, multi_min_distance)
	.map_try(|x| x)?
	.fold(1, U64.times)
	|> Ok

Ok(answer2) = solve2(all_regions, all_target_distances)

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
