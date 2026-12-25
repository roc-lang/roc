# Each T's codec method captures `n`, so checking rejects the method and every
# derived codec that calls it. A codec runs up to the rejected call: a list with
# no items never reaches it.
encode_items = |n, items_of| {
	T := [A(U64)].{
		encoder_for = |fmt| {
			enc = Str.encoder_for(fmt)
			|_, state| enc(Str.inspect(n), state)
		}
	}
	Json.to_str({ a: items_of(T.A(n)) })
}

wrap = |items| Json.to_str({ a: items })

encode_forwarded = |n| {
	T := [A(U64)].{
		encoder_for = |fmt| {
			enc = Str.encoder_for(fmt)
			|_, state| enc(Str.inspect(n), state)
		}
	}
	wrap([T.A(n)].drop_first(1))
}

main! = |args| {
	n = args.len()
	echo!("${encode_items(n, |item| [item].drop_first(1))}\n")
	echo!("${encode_forwarded(n)}\n")
	echo!("${encode_items(n, |item| [item])}\n")
	Ok({})
}
