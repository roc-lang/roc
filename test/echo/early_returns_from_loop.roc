# A function that returns from inside a loop whose carried tag changes on some
# passes. It is inlined where it is called, and the compiler clones the loop
# again once it finds that the tag cannot stay known.

Found : [None, One(U64), Two(U64, U64), Many(U64, U64, U64)]

find : List(U64), U64, (U64 -> U64) -> Found
find = |list, want, key| {
	if want == 0 {
		return None
	}
	if want == 1 {
		return One(want)
	}
	if want == 2 {
		return Two(want, want)
	}
	var $state = Two(want, 0)
	var $i = 0
	while $i < list.len() {
		item = key(list.get($i) ?? 0)
		if item == want {
			return One($i)
		}
		if item == want + 1 {
			return Two($i, item)
		}
		if item == want + 2 {
			return Many($i, item, want)
		}
		if item > 100 {
			$state = One(item)
		}
		$i = $i + 1
	}
	$state
}

main! = |args| {
	n = args.len()

	var $found = 0
	var $want = 0
	while $want < 12 + n {
		$found = $found + match find([5, 9, 200 + n, 4, 7], $want, |x| x + n) {
			None => 1
			One(a) => a * 3
			Two(a, b) => a * 5 + b
			Many(a, b, c) => a + b + c + 1000
		}
		$want = $want + 1
	}

	echo!("${$found.to_str()}\n")
	Ok({})
}
