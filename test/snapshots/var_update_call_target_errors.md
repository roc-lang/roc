# META
~~~ini
description=The left side of a var update call must be a var binding: an immutable binding, a top-level value, an undefined name, a field access and any other expression are each rejected with their own error; the target, arguments and handler of a rejected call are still canonicalized, so the names they use count as used and their errors are reported
type=snippet
~~~
# SOURCE
~~~roc
top_level = [1.U64]

f : List(U64) -> List(U64)
f = |items| {
	immutable = items
	immutable->append(1)
	top_level->append(2)
	$undefined->append(3)
	var $record = { list: items }
	$record.list->append(4)
	[1.U64]->append(5)
	extra = 6
	immutable->append(extra)
	immutable->append(missing)
	immutable
}
~~~
# EXPECTED
NIL
