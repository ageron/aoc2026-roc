import "data/day01.txt" as data : Str

Ok(ids) = data
	.trim()
	.split_on("\n")
	.map_try(U64.from_str)

item_counts = |list| list.fold(
	Dict.empty(),
	|counts, id| counts.update(
		id,
		|maybe_count| match maybe_count {
			Ok(count) => Ok(count + 1)
			Err(Missing) => Ok(1)
		},
	),
)

ids_sorted_by_counts = ids
	|> item_counts
	.to_list()
	.sort_by(|(_id, count)| count)
	.map(|(id, _count)| id)

product = |list| list.fold(1, |prod, item| prod * item)

answer1 = ids_sorted_by_counts.take_last(3) |> product

answer2 = ids_sorted_by_counts.take_first(3) |> product

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}
