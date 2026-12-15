# This function should probably be added to the stdlib
StdlibExtra :: {}.{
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

	map_try_with_index : List(a), (a, U64 -> Try(b, e)) -> Try(List(b), e)
	map_try_with_index = |list, func| {
		list.map_with_index(func).map_try(|r| r)
	}
}
