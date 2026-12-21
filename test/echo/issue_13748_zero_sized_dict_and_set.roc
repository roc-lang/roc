# A `Dict` whose key and value are both `{}` stores zero-sized entries, and so
# does a `Set({})`. The values depend on the argument list so no stage can fold
# them away.
main! = |args| {
	extra = List.len(args) > 100
	dict : Dict({}, {})
	dict = if extra Dict.empty() else Dict.single({}, {})
	set : Set({})
	set = if extra Set.empty() else Set.single({})
	grown = Set.insert(set, {})
	dict_len = Dict.len(dict)
	set_len = Set.len(grown)
	listed = List.len(Set.to_list(grown))
	folded = Set.fold(grown, 0, |acc, _| acc + 1)
	found = if Set.contains(grown, {}) "yes" else "no"
	echo!("${dict_len.to_str()} ${set_len.to_str()} ${listed.to_str()} ${folded.to_str()} ${found}")
	Ok({})
}
