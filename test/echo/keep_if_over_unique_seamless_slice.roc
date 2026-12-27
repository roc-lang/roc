# `List.drop_first` of a unique list is a seamless slice that is still the
# only reference to its items, and `List.swap` hands it back unique, so ARC
# proves the list `List.keep_if` asks about unique and answers its ownership
# query without reading the count. The in-place arm must then leave every
# slot of the shared allocation holding one live item: releasing the slice
# releases them all. The same strings are also held by `backup`, so a
# rejected or moved string released a second time would be freed while
# `backup` still holds it, and the strings built afterwards would take its
# memory. The item count comes from the argument count so no stage can fold
# it.

main! = |args| {
	n = if List.len(args) > 100 0 else 7
	var $strs = List.with_capacity(n)
	for i in (0.U64).until(n) {
		word = if i % 2 == 0 "drop" else "keep"
		$strs = $strs.append("${word} heap string ${i.to_str()} padded out to stay on the heap")
	}
	backup = List.concat($strs, [])
	swapped = $strs.drop_first(1).swap(0, 0) ?? []
	kept = swapped.keep_if(|s| s.starts_with("keep"))
	echo!("${Str.inspect(kept)}\n")
	var $fresh = []
	for j in (0.U64).until(n * 8) {
		$fresh = $fresh.append("fresh string ${j.to_str()} built after the filter, padded out")
	}
	echo!("${Str.inspect(backup)}\n${$fresh.len().to_str()}\n")
	Ok({})
}
