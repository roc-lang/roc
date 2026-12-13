app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# https://github.com/roc-lang/roc/issues/13591
# List.insert into a uniquely owned list with spare capacity, and List.rev of a
# uniquely owned list, both update the list in place and allocate nothing.
run! : Str => Str
run! = |input| {
	offset = Str.count_utf8_bytes(input)

	# A constant capacity is reserved at compile time and allocated when the
	# list first grows, so the count starts before the list is created: making
	# and filling it allocates once, and the inserts themselves allocate nothing.
	insert_before = Host.alloc_count!()
	var $inserted = List.with_capacity(32)
	var $i = 0
	while $i < 32 {
		# Insert at the front so every element shifts.
		$inserted = match List.insert($inserted, 0, offset + $i) {
			Ok(list) => list
			Err(OutOfBounds) => []
		}
		$i = $i + 1
	}
	insert_allocs = Host.alloc_count!() - insert_before

	var $reversed = List.with_capacity(8)
	$reversed = List.append($reversed, offset + 1)
	$reversed = List.append($reversed, offset + 2)
	$reversed = List.append($reversed, offset + 3)
	$reversed = List.append($reversed, offset + 4)
	rev_before = Host.alloc_count!()
	var $j = 0
	while $j < 101 {
		$reversed = List.rev($reversed)
		$j = $j + 1
	}
	rev_allocs = Host.alloc_count!() - rev_before

	expect List.len($inserted) == 32
	expect List.first($inserted) == Ok(offset + 31)
	expect List.last($inserted) == Ok(offset)
	expect $reversed == [offset + 4, offset + 3, offset + 2, offset + 1]
	"insert length: ${List.len($inserted).to_str()}, insert allocations: ${insert_allocs.to_str()}, rev allocations: ${rev_allocs.to_str()}"
}
