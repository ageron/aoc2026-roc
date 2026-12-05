import "data/day04.txt" as data : Str

barcodes = data
	.trim()
	.split_on("\n")
	.map(Str.to_utf8)

find_instructions : List(U8), U64 -> Try(List(U8), [InvalidLength])
find_instructions = |barcode, length| {
	barcode
		|> fold_try_with_index(
			List.repeat('?', length),
			|instructions, color, index| {
				if color == '?' {
					Ok(instructions)
				} else {
					match instructions.replace(index % length, color) {
						Ok(replace_output) => {
							if replace_output.prev == '?' or replace_output.prev == color {
								Ok(replace_output.list)
							} else {
								Err(InvalidLength)
							}
						}
						Err(OutOfBounds) => crash "Unreachable for non-empty barcode"
					}
				}
			},
		)
}

smallest_number_of_instructions : List(U8) -> U64
smallest_number_of_instructions = |barcode| {
	for length in 1..<barcode.len() {
		if (find_instructions(barcode, length).is_ok()) return length
	}
	barcode.len()
}

answer1 = barcodes.map(smallest_number_of_instructions).sum()

answer2 = barcodes.join() |> smallest_number_of_instructions

main! = |_args| {
	echo!("${answer1.to_str()}\n")
	echo!("${answer2.to_str()}\n")
	Ok({})
}

# This function should be added to the stdlib
fold_try_with_index : List(a), s, (s, a, U64 -> Try(s, e)) -> Try(s, e)
fold_try_with_index = |list, init, func| {
	list
		.fold_with_index_until(
			Ok(init),
			|maybe_state, elem, index| {
				match maybe_state {
					Ok(state) => match func(state, elem, index) {
						Ok(new_state) => Continue(Ok(new_state))
						Err(err) => Break(Err(err))
					}
					Err(_) => crash "Unreachable: state is never changed to Err"
				}
			},
		)
}
