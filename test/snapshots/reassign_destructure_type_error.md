# META
~~~ini
description=A destructuring reassignment that fails to type-check binds none of its new names, so their later uses are retired along with it, while the reassigned var keeps its earlier value
type=snippet
~~~
# SOURCE
~~~roc
f : U64 -> U64
f = |n| {
	var $x = n
	(a, $x) = (1.U64, "s")
	a + $x
}
~~~
# EXPECTED
NIL
