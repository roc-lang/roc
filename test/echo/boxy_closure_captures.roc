# Closures over values of type variables, in every ownership shape.

run : (() -> r) -> r
run = |f| f()

twice : (() -> r) -> (r, r)
twice = |f| (f(), f())

append_in : List(a), a -> List(a)
append_in = |list, item| run(|| list.append(item))

# One capture is consumed, one only read, one unused by one branch.
mixed : List(a), List(a), a, Bool -> (List(a), U64)
mixed = |xs, ys, item, flag| run(|| if flag (xs.append(item), ys.len()) else (ys, xs.len()))

shared : List(a), a -> (List(a), List(a))
shared = |list, item| twice(|| list.append(item))

keep : List(a), a -> (List(a), U64)
keep = |list, item| {
	longer = run(|| list.append(item))
	(longer, list.len())
}

# A closure that returns closures over its captures.
stage : List(a), a -> (() -> (() -> List(a)))
stage = |list, item| || {
	grown = list.append(item)
	|| grown.append(item)
}

# A local function used as a value inside itself, over a captured value.
apply : (U64 -> r), U64 -> r
apply = |f, n| f(n)

nested : a, U64 -> List(a)
nested = |item, count| {
	go = |n| if n == 0 [item] else apply(go, n - 1).append(item)
	run(|| apply(go, count))
}

pairs : List(a), List(b) -> List((a, b))
pairs = |xs, ys| xs.fold([], |acc, x| ys.fold(acc, |inner, y| inner.append((x, y))))

steps : List(a), a, U64 -> List(a)
steps = |list, extra, n| {
	var $f = || list
	var $i = 0
	while $i < n {
		prev = $f
		$f = || prev().append(extra)
		$i = $i + 1
	}
	$f()
}

records : { items : List(a), name : Str }, a -> { items : List(a), name : Str }
records = |rec, item| run(|| { ..rec, items: rec.items.append(item) })

long = "a string long enough to be allocated on the heap"

main! = |_args| {
	s = [long.concat("1"), long.concat("2")]
	echo!(Str.inspect(append_in(s, long.concat("3"))))
	echo!(Str.inspect(append_in([1.U8, 2], 3)))
	echo!(Str.inspect(mixed([1.U64], [2, 3], 4, Bool.True)))
	echo!(Str.inspect(mixed(s, s, long.concat("4"), Bool.False)))
	echo!(Str.inspect(shared(s, long.concat("5"))))
	echo!(Str.inspect(keep([long.concat("6")], long.concat("7"))))
	st = stage([long.concat("8")], long.concat("9"))
	inner = st()
	echo!(Str.inspect((inner(), inner(), st()())))
	echo!(Str.inspect(nested(long.concat("n"), 3)))
	echo!(Str.inspect(nested(7.U64, 3)))
	echo!(Str.inspect(pairs(s, [1.U8, 2])))
	echo!(Str.inspect(steps([long.concat("s")], long.concat("t"), 4)))
	echo!(Str.inspect(records({ items: [[1.U8], [2]], name: long.concat("r") }, [3])))
	echo!(Str.inspect(append_in([{}, {}], {})))
	Ok({})
}
