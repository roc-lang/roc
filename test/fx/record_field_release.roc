app [main!] { pf: platform "./platform/main.roc" }

import pf.Host
import pf.Stdout

# A field of a record is released right after its last read, even while the
# record itself is still read afterwards for another field or for a number,
# rather than when the record is read for the last time. Each field here is
# read through a borrow (`List.any` lends its list), so nothing takes it out
# of the record. The record builders recurse so that they stay calls while
# the functions destructuring their results are inlined, which places each
# field read at its use. The host counts how many boxes from
# `Host.boxed_add!` have been dropped.

dropped! : Str => Str
dropped! = |count| if Host.boxed_drop_report!().starts_with("drops primitive=${count} ") { "released" } else { "STILL ALIVE" }

boxes! : I64 => List(Box(I64 -> I64))
boxes! = |n| [Host.boxed_add!(n)]

total : List(Box(I64 -> I64)) -> I64
total = |items| if items.any(|boxed| Box.unbox(boxed)(1) > 0) 1 else 0

Pair : { first : List(Box(I64 -> I64)), second : List(Box(I64 -> I64)) }

pair! : I64 => Pair
pair! = |n| if n > 1000 pair!(n - 1000) else { first: boxes!(n), second: boxes!(n + 1) }

Tagged : { items : List(Box(I64 -> I64)), tag : I64 }

tagged! : I64 => Tagged
tagged! = |n| if n > 1000 tagged!(n - 1000) else { items: boxes!(n), tag: n }

Triple : { hidden : List(I64), first : List(Box(I64 -> I64)), second : List(Box(I64 -> I64)) }

triple! : I64 => Triple
triple! = |n| if n > 1000 triple!(n - 1000) else { hidden: [1, 2], first: boxes!(n), second: boxes!(n + 1) }

run! : (() => I64) => I64
run! = |thunk| thunk()

# `second` is read after `first`'s last read.
siblings! : I64 => {}
siblings! = |n| {
	{ first, second } = pair!(n)
	a = total(first)
	Stdout.line!("first ${a.to_str()}: ${dropped!("1")}")
	b = total(second)
	Stdout.line!("second ${b.to_str()}: ${dropped!("2")}")
}

# `tag` is read after the last read of `items`, which a closure makes.
captured! : I64 => {}
captured! = |n| {
	{ items, tag } = tagged!(n)
	got = run!(|| total(items))
	Stdout.line!("captured ${got.to_str()}: ${dropped!("3")}")
	Stdout.line!("tag ${tag.to_str()}")
}

# `hidden` feeds a `for` loop (a borrowed join parameter), then `first` dies before `second` is read.
for_loop_sibling! : I64 => {}
for_loop_sibling! = |n| {
	{ hidden, first, second } = triple!(n)
	var $sum = 0
	for k in hidden {
		$sum = $sum + k
	}
	a = total(first)
	Stdout.line!("for_loop first ${(a + $sum).to_str()}: ${dropped!("4")}")
	b = total(second)
	Stdout.line!("for_loop second ${b.to_str()}: ${dropped!("5")}")
}

main! = || {
	Host.reset_boxed_drop_report!()
	siblings!(40)
	captured!(50)
	for_loop_sibling!(60)
}
