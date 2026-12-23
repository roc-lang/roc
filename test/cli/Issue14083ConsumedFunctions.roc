# https://github.com/roc-lang/roc/issues/14083
# A function consumed as it is, rather than bound to a name or stored in a
# value, has one type: the one its consumer gives it.

mutable = |n| {
	var $f = |x| x
	var $i = 0.U8
	var $total = n
	while $i < 2 {
		$total = $f($total)
		$f = |x| x + n
		$i = $i + 1
	}
	$total
}

expect mutable(3.U8) == 6
expect mutable(3.I64) == 6

mutable_method = |value| {
	var $show = |x| x.to_str()
	first = $show(value)
	$show = |_| "changed"
	first.concat($show(value))
}

expect mutable_method(1.U8) == "1changed"
expect mutable_method(2.I64) == "2changed"

inspected = |value| match |x| x.to_str() {
	show => show(value)
}

expect inspected(4.U8) == "4"
expect inspected(5.I64) == "5"

returned = |early| {
	if early {
		return |x| x.to_str()
	}
	|_| "late"
}

expect returned(Bool.True)(6.U8) == "6"
expect returned(Bool.False)(7.I64) == "late"

recursive = |n| {
	go = |left, f| {
		var $g = f
		$g = |x| x + 1
		if left == 0.U8 {
			f(n)
		} else {
			go(left - 1, $g)
		}
	}
	go(2, |x| x)
}

expect recursive(10.U8) == 11
expect recursive(20.I64) == 21

capturing = |value| {
	var $pair = |x| {
		inner = |y| (x, y)
		inner(value)
	}
	first = $pair(value)
	$pair = |x| (x, value)
	(first, $pair(value))
}

expect capturing(1.U8) == ((1, 1), (1, 1))
expect capturing("s") == (("s", "s"), ("s", "s"))

# Nothing in these definitions decides the parameter's type, so each constant
# quantifies it, and its method comes from the use.
shout = {
	var $g = |s| s.concat("!")
	$g
}

shown = match |x| x.to_str() {
	f => f
}

expect shout("a") == "a!"
expect shown(1.U8) == "1"
expect shown(2.I64) == "2"

stored = {
	r = { same: |x| x, size: |l| List.len(l) }
	t = (|s| Str.concat(s, "!"), 1.U8)
	{ text: (r.same)("a"), size: (r.size)([1.U8, 2]), loud: (t.0)("b") }
}

expect stored == { text: "a", size: 2, loud: "b!" }
