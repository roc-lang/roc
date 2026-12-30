# Loops whose results come out of `break`s while the loop's body ends in
# another loop, so what follows the outer loop has several ways in.

totals : U64 -> (U64, U64, U64)
totals = |len| {
	var $a = 0.U64
	var $x = 0.U64
	var $count = len
	while $count > 132 {
		var $step = 0.U64
		while $step < 32 {
			$a = $a + 1
			$x = $x + 2
			$step = $step + 1
		}
		$count = $count - 128
	}
	($a, $x, $count)
}

Found : [Low(U64), High(U64), Missing]

search : List(U64), U64 -> (Found, U64)
search = |items, wanted| {
	var $found = Missing
	var $seen = 0.U64
	for item in items {
		var $tries = 0.U64
		while $tries < 3 {
			$seen = $seen + 1
			$tries = $tries + 1
			if $tries == item {
				break
			}
		}
		if item == wanted {
			$found = if $seen > 6 {
				High($seen)
			} else {
				Low($seen)
			}
			break
		}
	}
	($found, $seen)
}

Item : { key : U64, pos : U64 }

compare : Item, Item -> [Before, Same, After]
compare = |a, b| if a.key < b.key {
	Before
} else if a.key > b.key {
	After
} else {
	Same
}

# 132 items is the shortest list sorted by partitioning, whose first loop over
# whole blocks then runs no pass.
misplaced : U64 -> U64
misplaced = |n| {
	var $seed = 139.U64
	var $items = []
	var $i = 0.U64
	while $i < n {
		$seed = ($seed * 1103515245 + 12345) % 2147483648
		$items = $items.append({ key: ($seed // 65536) % 2, pos: $i })
		$i = $i + 1
	}
	sorted = List.sort_with($items, compare)
	var $misplaced = 0.U64
	var $previous = { key: 0, pos: 0 }
	for item in sorted {
		if item.key < $previous.key or (item.key == $previous.key and item.pos < $previous.pos) {
			$misplaced = $misplaced + 1
		}
		$previous = item
	}
	$misplaced
}

main! = |args| {
	extra = List.len(args) - List.len(args)
	echo!("${Str.inspect([totals(extra + 130), totals(extra + 133), totals(extra + 330)])}\n")
	echo!("${Str.inspect([search([3, 1, 2, 9], extra + 1), search([3, 1, 2, 9], extra + 9), search([3], extra + 5)])}\n")
	echo!("${Str.inspect([misplaced(extra + 131), misplaced(extra + 132), misplaced(extra + 133)])}\n")
	Ok({})
}
