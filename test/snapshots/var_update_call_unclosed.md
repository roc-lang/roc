# META
~~~ini
description=An unclosed argument list in a malformed var update call ends at the enclosing block, so later definitions still parse
type=snippet
~~~
# SOURCE
~~~roc
f = |items| {
	var $list = items
	$list->(List.append
	$list
}

g = 1
~~~
# EXPECTED
NIL
