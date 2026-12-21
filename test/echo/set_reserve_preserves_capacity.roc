# `Set.reserve` and `Dict.reserve` on a unique value must keep existing capacity
# when `dict_ensure_capacity` takes the no-grow branch, instead of retaining the
# entries list across `list_reserve` and copying it down to `len + additional`.

Key := { raw : U8, payload : Str, nested : List(Str) }.{
	is_eq : Key, Key -> Bool
	is_eq = |a, b| a.raw % 32 == b.raw % 32

	to_hash : Key, Hasher -> Hasher
	to_hash = |_, hasher| Hasher.write_u64(hasher, 0)
}

make : U8 -> Key
make = |raw| {
	payload = "a heap allocated Set key representative: ${raw.to_str()}"
	Key.{ raw, payload, nested: [payload, payload] }
}

apply_set : Set(Key), [Reserve(U64), ReserveAgain(U64), Insert(Key)] -> Set(Key)
apply_set = |set, op| match op {
	Reserve(extra) => set.reserve(extra)
	ReserveAgain(extra) => set.reserve(extra)
	Insert(k) => set.insert(k)
}

apply_dict : Dict(Key, U64), [Reserve(U64), ReserveAgain(U64), Insert(Key, U64)] -> Dict(Key, U64)
apply_dict = |dict, op| match op {
	Reserve(extra) => dict.reserve(extra)
	ReserveAgain(extra) => dict.reserve(extra)
	Insert(k, v) => dict.insert(k, v)
}

main! = |args| {
	cap = if List.len(args) > 100 0 else 50

	var $set = Set.with_capacity(cap).insert(make(1)).insert(make(2))
	set_before = $set.capacity()
	for op in [Insert(make(3)), Reserve(1), ReserveAgain(1)] {
		$set = apply_set($set, op)
	}
	set_after = $set.capacity()

	var $dict = Dict.with_capacity(cap).insert(make(1), 1).insert(make(2), 2)
	dict_before = $dict.capacity()
	for op in [Insert(make(3), 3), Reserve(1), ReserveAgain(1)] {
		$dict = apply_dict($dict, op)
	}
	dict_after = $dict.capacity()

	echo!("set ${set_before.to_str()} ${set_after.to_str()} ${Str.inspect(set_after >= set_before)}\n")
	echo!("dict ${dict_before.to_str()} ${dict_after.to_str()} ${Str.inspect(dict_after >= dict_before)}\n")
	Ok({})
}
