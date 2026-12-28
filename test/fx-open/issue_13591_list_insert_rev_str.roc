# repro for https://github.com/roc-lang/roc/issues/13591
# List.insert and List.rev give the right items and release every heap string
# exactly once, whether the list is unique, shared, or a seamless slice.
app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

heap_strs : Str, U64 -> List(Str)
heap_strs = |seed, count| {
	var $out = List.with_capacity(count)
	var $i = 0
	while $i < count {
		$out = $out.append("${$i.to_str()} ${seed}: a string long enough to live on the heap")
		$i = $i + 1
	}
	$out
}

short : List(Str) -> Str
short = |list| Str.join_with(list.map(|s| s.split_first(" ").map_ok(|pair| pair.before).ok_or("?")), ",")

show_try : Try(List(Str), [OutOfBounds]) -> Str
show_try = |result| match result {
	Ok(list) => short(list)
	Err(OutOfBounds) => "OutOfBounds"
}

main! = |args| {
	seed = args.first().ok_or("seed")
	extra = "X ${seed}: a string long enough to live on the heap"

	# Unique lists, inserting at the front, the middle, the end, and past it.
	Stdout.line!("unique insert 0: ${show_try(heap_strs(seed, 4).insert(0, extra))}")
	Stdout.line!("unique insert 2: ${show_try(heap_strs(seed, 4).insert(2, extra))}")
	Stdout.line!("unique insert 4: ${show_try(heap_strs(seed, 4).insert(4, extra))}")
	Stdout.line!("unique insert 5: ${show_try(heap_strs(seed, 4).insert(5, extra))}")
	Stdout.line!("empty insert 0: ${show_try(List.with_capacity(2).insert(0, extra))}")

	# Unique list with spare capacity, filled by repeated inserts.
	var $grown = List.with_capacity(8)
	var $i = 0
	while $i < 6 {
		$grown = match $grown.insert($i // 2, "${$i.to_str()} ${seed}: a string long enough to live on the heap") {
			Ok(list) => list
			Err(OutOfBounds) => []
		}
		$i = $i + 1
	}
	Stdout.line!("grown: ${short($grown)}")

	# Shared lists: the original must keep its items.
	shared = heap_strs(seed, 3)
	shared_inserted = shared.insert(1, extra)
	shared_reversed = shared.rev()
	Stdout.line!("shared: ${short(shared)} / ${show_try(shared_inserted)} / ${short(shared_reversed)}")

	# Unique reverses of even and odd lengths, and of short lists.
	Stdout.line!("rev 4: ${short(heap_strs(seed, 4).rev())}")
	Stdout.line!("rev 5: ${short(heap_strs(seed, 5).rev())}")
	Stdout.line!("rev 1: ${short(heap_strs(seed, 1).rev())}")
	Stdout.line!("rev 0: ${short(heap_strs(seed, 0).rev())}")

	# Seamless slices, both unique and sharing their parent.
	parent = heap_strs(seed, 6)
	shared_slice = parent.sublist({ start: 1, len: 4 })
	Stdout.line!("shared slice: ${short(shared_slice.rev())} / ${show_try(shared_slice.insert(2, extra))} / ${short(shared_slice)} / ${short(parent)}")
	Stdout.line!("unique slice rev: ${short(heap_strs(seed, 6).drop_first(2).rev())}")
	Stdout.line!("unique slice insert: ${show_try(heap_strs(seed, 6).drop_first(2).insert(1, extra))}")
	Stdout.line!("unique slice append-insert: ${show_try(heap_strs(seed, 6).drop_last(2).insert(4, extra))}")
	Ok({})
}
