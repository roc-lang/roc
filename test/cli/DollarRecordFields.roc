# Record fields whose names start with `$`, destructured into `var`s with the
# `var $name` field shorthand and then reassigned.
counters : U64 -> { $foo : U64, $bar : U64, foo : U64 }
counters = |n| {
	{ var $foo, var $bar } = { $foo: 1, $bar: 2 }
	$foo = $foo + n
	$bar = $bar * $foo
	{ $foo, $bar } = { $foo: $bar, $bar: $foo }
	{ $foo, $bar, foo: $foo + $bar }
}

bump = |{ var $count, step }| {
	$count = $count + step
	{ $count }
}

read_fields = |record| {
	{ $foo: foo, bar } = record
	foo + bar
}

describe : { $foo : U64 } -> Str
describe = |record| match record {
	{ $foo: 0 } => "zero"
	{ $foo: foo } => foo.to_str()
}

saved_then_changed = || {
	{ var $foo, var $bar } = { $foo: 1, $bar: 2 }
	$foo = $foo + $bar
	saved = { $foo, $bar }
	$bar = $bar + 9
	{ saved, current: { $foo, $bar } }
}

saved_then_changed_explicit = || {
	{ x: var $foo, y: var $bar, z: fixed } = { x: 1, y: 2, z: 5 }
	$foo = $foo + $bar
	saved = { x: $foo, y: $bar, z: fixed }
	$bar = $bar + fixed
	{ saved, current: { x: $foo, y: $bar, z: fixed } }
}

expect saved_then_changed() == { saved: { $foo: 3, $bar: 2 }, current: { $foo: 3, $bar: 11 } }

expect saved_then_changed_explicit() == { saved: { x: 3, y: 2, z: 5 }, current: { x: 3, y: 7, z: 5 } }

expect counters(10) == { $foo: 22, $bar: 11, foo: 33 }

expect bump({ $count: 1, step: 4 }).$count == 5

expect {
	record = { $foo: 3, foo: 4 }
	updated = { ..record, $foo: 30 }
	read_fields({ $foo: updated.$foo, bar: record.foo }) == 34
}

expect describe({ $foo: 0 }) == "zero" and describe({ $foo: 7 }) == "7"

main! = |_| {
	result = counters(10)
	echo!("${result.$foo.to_str()} ${result.$bar.to_str()} ${result.foo.to_str()}")
	Ok({})
}
