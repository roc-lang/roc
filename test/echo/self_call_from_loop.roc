# A function that calls itself where it returns from inside a loop, with another
# tag in its state. The compiler clones both the loop and the function's body
# again once it finds that their tags cannot stay known.

State : { at : [Start, Near(U64), Far(U64, U64)], left : U64 }

walk : List(U64), U64, State -> U64
walk = |list, want, state| {
	if state.left == 0 {
		return match state.at {
			Start => 0
			Near(a) => a
			Far(a, b) => a * 10 + b
		}
	}
	var $seen = Near(want)
	var $i = 0
	while $i < list.len() {
		item = list.get($i) ?? 0
		if item == want {
			return walk(list, want + 1, { at: Far($i, item), left: state.left - 1 })
		}
		if item == want + 40 {
			return walk(list, want + 2, { at: Near(item), left: state.left - 1 })
		}
		$seen = if item > 100 {
			Far(item, $i)
		} else {
			$seen
		}
		$i = $i + 1
	}
	match $seen {
		Near(a) => a + 2
		Far(a, b) => a + b + 3
	}
}

main! = |args| {
	n = args.len()

	var $walked = 0
	var $start = 0
	while $start < 60 {
		$walked = $walked + walk([5, 9, 200 + n, 4, 7, 6, 45], $start, { at: Start, left: 3 })
		$start = $start + 1
	}

	echo!("${$walked.to_str()}\n")
	Ok({})
}
