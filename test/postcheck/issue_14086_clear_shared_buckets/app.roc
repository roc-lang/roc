app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/14086
# `updated` has its own entry list and shares its bucket table with `original`,
# which stays in use. Clearing `updated` must not allocate.
# The result is the length of the final dictionary, plus 100 if any lookup in
# it or in `original` is wrong: 1 without the clear and 0 with it.
probe : { clear : U64, form : U64, key : U64 } -> U64
probe = |{ clear, form, key }| {
	original : Dict(U64, U64)
	original = Dict.single(key, 10)
	updated = if (form == 0) original.insert(key, 20) else original.map(|_, value| value + 10)
	final = if (clear == 1) updated.clear() else updated
	expected = if (clear == 1) 0 else 20
	if final.get(key).ok_or(0) == expected and original.len() == 1 and original.get(key).ok_or(0) == 10 {
		final.len()
	} else {
		final.len() + 100
	}
}
