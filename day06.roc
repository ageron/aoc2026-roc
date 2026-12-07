import "data/day06.txt" as data : Str

parse_instruction = |line| match line.split_on("-") {
	[id1_str, neighbor_ids_str] => {
		id1 = U64.from_str(id1_str)?
		neighbor_ids_str
			.split_on(",")
			.map_try(U64.from_str)?
			.join_map(|id2| [(id1, id2), (id2, id1)])
			|> Ok
	}
	_ => Err(InvalidInstruction)
}

Ok(instructions) = data.trim().split_on("\n").map_try(parse_instruction)

graph = instructions.join().fold(
	Dict.empty(),
	|acc, (id1, id2)| acc.update(id1, |existing| Ok((existing ?? []).append(id2))),
)

neighbors = |id| graph.get(id) ?? []

build_square : () -> Try(List(List(U64)), [ListWasEmpty, NotFound])
build_square = || {
	border_vertices = |id, unvisited, acc| {
		next_id = unvisited.find_first(|neighbor_id| neighbors(neighbor_id).len() < 4)?
		next_acc = acc.append(next_id)
		next_neighbors = neighbors(next_id)
		if next_neighbors.len() == 2 {
			Ok(next_acc)
		} else {
			border_vertices(next_id, next_neighbors.drop_if(|neighbor_id| neighbor_id == id), next_acc)
		}
	}

	append_next_rows = |prev_row, visited, rows| {
		next_row = prev_row.map_try(|id| neighbors(id).drop_if(|neighbor_id| visited.contains(neighbor_id)).first())?
		next_rows = rows.append(next_row)
		if neighbors(next_row.last()?).len() == 2 {
			Ok(next_rows)
		} else {
			append_next_rows(next_row, visited.union(Set.from_list(next_row)), next_rows)
		}
	}

	(corner_id, corner_neighbors) = graph.to_list().find_first(|(_id, node_neighbors)| node_neighbors.len() == 2)?
	row0 = border_vertices(corner_id, corner_neighbors, [corner_id])?
	append_next_rows(row0, Set.from_list(row0), [row0])
}

Ok(square) = build_square()

middle_index = square.len() // 2

Ok(answer1) = (square.get(middle_index) ?? []).get(middle_index)

coords = square.fold_with_index(Dict.empty(), |acc, row, y|
	row.fold_with_index(acc, |row_acc, id, x| row_acc.insert(id, (x.to_i64_wrap(), y.to_i64_wrap()))))

sub = |(x1, y1), (x2, y2)| (x1 - x2, y1 - y2)

add = |(x1, y1), (x2, y2)| (x1 + x2, y1 + y2)

transforms = [
	|(x, y)| (x, y),
	|(x, y)| (x, -y),
	|(x, y)| (-x, y),
	|(x, y)| (-x, -y),
	|(x, y)| (y, x),
	|(x, y)| (y, -x),
	|(x, y)| (-y, x),
	|(x, y)| (-y, -x),
]

find_2026_coordinates = |target1, target2, target3| {
	pos1 = coords.get(1)?
	offset2 = sub(coords.get(2)?, pos1)
	offset3 = sub(coords.get(3)?, pos1)
	offset2026 = sub(coords.get(2026)?, pos1)
	target_offset2 = sub(target2, target1)
	target_offset3 = sub(target3, target1)
	matching_transform = transforms.find_first(|transform|
		transform(offset2) == target_offset2 and transform(offset3) == target_offset3)?
	Ok(add(matching_transform(offset2026), target1))
}

Ok((x2026, y2026)) = find_2026_coordinates((47, 30), (29, 59), (56, 35))

answer2 = "${x2026.to_str()},${y2026.to_str()}"

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2}\n")
	Ok({})
}
