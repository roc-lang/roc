# A function that returns an iterator is compiled twice, and both copies pass
# `==` where a caller's own function type is stored differently.
Color : [Red, Green, Blue]

lookup : U8 -> Color
lookup = |byte| if (byte > 100) Red else if (byte > 50) Green else Blue

items : List(U8), (U8 -> value), (value, value -> Bool) -> Iter({ value : value })
items = |bytes, look, same| {
	Iter.custom(
		{ at: 0 },
		Err(Unknown),
		|state| {
			match List.get(bytes, state.at) {
				Ok(byte) => {
					value = look(byte)
					if (same(value, value)) Ok(({ value: value }, { at: state.at + 1 })) else Err(NoMore)
				}
				Err(_) => Err(NoMore)
			}
		},
	)
}

colors : List(U8) -> Iter({ value : Color })
colors = |bytes| items(bytes, lookup, |left, right| left == right)

main! = |_| {
	found = Iter.fold(colors([1, 60, 120]), [], |list, item| list.append(item.value))
	echo!("${Str.inspect(found)}\n")
	Ok({})
}
