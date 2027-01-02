app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13793
# Each round pushes a record onto a deep stack, binds it with
# `match $stack.last()`, pops it with `drop_last(1)`, and then reads a field
# of the bound record. Nothing else holds the stack, so it shrinks and grows
# in place and `n` rounds allocate a number of times that grows less than
# linearly in n.
push_and_pop : U64, U64 -> U64
push_and_pop = |depth, rounds| {
	var $stack = List.repeat({ text: [0], offset: 0 }, depth)
	var $total = 0.U64
	var $r = 0.U64
	while $r < rounds {
		$stack = $stack.append({ text: [1, 2, 3], offset: $r })
		match $stack.last() {
			Ok(top) => {
				$stack = $stack.drop_last(1)
				$total = $total + top.offset
			}
			Err(ListWasEmpty) => {}
		}
		$r = $r + 1
	}
	$total
}

probe : U64 -> U64
probe = |n| push_and_pop(64, n)
