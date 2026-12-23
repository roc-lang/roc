app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# `List.set` hands both the list and a refcounted item back when the index is
# out of bounds. Whatever the caller still does with the item, a write to a
# uniquely owned list that the caller keeps only for the failure must update
# the list in place, so a loop of writes allocates nothing.
fallback_reads_both : List(Str), U64, Str -> List(Str)
fallback_reads_both = |strs, index, item| match strs.set(index, item) {
	Ok(next) => next
	Err(OutOfBounds) => strs.append(item)
}

success_reads_item : List(Str), U64, Str -> List(Str)
success_reads_item = |strs, index, item| match strs.set(index, item) {
	Ok(next) => if item.is_empty() {
		[]
	} else {
		next
	}
	Err(OutOfBounds) => strs
}

record_success_reads_item : { strs : List(Str), writes : U64 }, U64, Str -> { strs : List(Str), writes : U64 }
record_success_reads_item = |record, index, item| match record.strs.set(index, item) {
	Ok(next) => {
		strs: next,
		writes: if item.is_empty() {
			0
		} else {
			record.writes + 1
		},
	}
	Err(OutOfBounds) => record
}

write_all : List(Str), Str -> List(Str)
write_all = |strs, item| {
	count = strs.len()
	var $strs = strs
	var $failed = Bool.False
	var $index = 0
	while $index < count and !$failed {
		match $strs.set($index, item) {
			Ok(next) => {
				$strs = next
			}
			Err(OutOfBounds) => {
				$failed = Bool.True
			}
		}
		$index = $index + 1
	}
	$strs
}

written : List(Str), Str -> U64
written = |strs, item| List.count_if(strs, |str| str == item)

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input) * 2
	old = "original-long-heap-string-${n.to_str()}"
	item = "replacement-long-heap-string-${n.to_str()}"
	var $both = List.repeat(old, n)
	var $reused = List.repeat(old, n)
	var $record = { strs: List.repeat(old, n), writes: 0 }
	looped_from = List.repeat(old, n)

	before = Host.alloc_count!()
	var $i = 0
	while $i < n {
		$both = fallback_reads_both($both, $i, item)
		$reused = success_reads_item($reused, $i, item)
		$record = record_success_reads_item($record, $i, item)
		$i = $i + 1
	}
	looped = write_all(looped_from, item)
	allocs = Host.alloc_count!() - before

	# A list still read after the write must be copied, not changed, and a
	# failed write hands back the list and the item it was given.
	shared = List.repeat(old, n)
	changed = fallback_reads_both(shared, 0, item)
	expect written(shared, item) == 0
	expect written(changed, item) == 1
	appended = fallback_reads_both(List.repeat(old, n), n, item)
	expect appended.len() == n + 1 and written(appended, item) == 1
	expect success_reads_item(shared, n, item) == shared
	expect record_success_reads_item({ strs: shared, writes: 5 }, n, item) == { strs: shared, writes: 5 }

	counts = [written($both, item), written($reused, item), written($record.strs, item), $record.writes, written(looped, item)]
	"writes: ${Str.join_with(counts.map(|count| count.to_str()), " ")}, allocations: ${allocs.to_str()}"
}
