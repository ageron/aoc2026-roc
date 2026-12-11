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

a.Hashable : where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]

min_distance : Grid, a, a, (Grid, a -> List(a)) -> Try(U64, [Unreachable]) where [a.Hashable]
min_distance = |grid, start, goal, neighbors| {
	bfs = |frontier, visited, dist|
		if frontier.is_empty() {
			Err(Unreachable)
		} else if frontier.contains(goal) {
			Ok(dist)
		} else {
			next = frontier
				.to_list()
				.join_map(|p| neighbors(grid, p))
				|> Set.from_list
				|> Set.difference(visited)
			bfs(next, visited.union(next), dist + 1)
		}

	init = Set.single(start)
	bfs(init, init, 0)
}

choose_targets : Region -> Try(List({ shelter_pos : Pos, distance : U64 }), _)
choose_targets = |region| {
	region.robots
		.map_try(
			|robot_pos| {
				region.shelters.keep_oks(
					|shelter_pos| {
						distance = min_distance(region.grid, robot_pos, shelter_pos, neighbors1)?
						Ok({ shelter_pos, distance })
					},
				).first()
			},
		)
}

Ok(all_target_distances) = all_regions.map_try(choose_targets)

all_targets : List(List(Pos))
all_targets = all_target_distances.map(
	|region_targets| {
		region_targets
			.map(|{ shelter_pos, distance: _ }| shelter_pos)
	},
)

answer1 = all_target_distances
	.map(
		|region_targets| region_targets
			.map(|{ shelter_pos: _, distance }| distance)
			.sum(),
	)
	.fold(1, U64.times)

neighbors2 : Grid, List(Pos) -> List(List(Pos))
neighbors2 = |grid, multipos| {
	[Up, Down, Left, Right]
		.map(|dir| multipos.map(|robot_pos| move(grid, robot_pos, dir)))
		.keep_if(|mp| mp != multipos)
}

multi_min_distance : Region, List(Pos) -> Try(U64, _)
multi_min_distance = |region, targetss| {
	min_distance(region.grid, region.robots, targetss, neighbors2)
}

solve2 = |regions, targetss| regions
	.map2(targetss, |region, region_targets| multi_min_distance(region, region_targets))
	.map_try(|x| x)?
	.fold(1, U64.times)
	|> Ok

answer2 = Ok(solve2(all_regions, all_targets))

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
