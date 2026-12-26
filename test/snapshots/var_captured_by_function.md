# META
~~~ini
description=A function cannot read a var declared outside it, but can capture a constant holding its value
type=snippet
~~~
# SOURCE
~~~roc
reads_outer = |items| {
	var $total = 0
	for item in items {
		$total = $total + item
	}
	items.map(|item| item / $total)
}

reads_constant = |items| {
	var $total = 0
	for item in items {
		$total = $total + item
	}
	total = $total
	items.map(|item| item / total)
}

name_is_taken = |items| {
	var $items = items
	$items = $items.append(1)
	|item| $items.append(item)
}

reads_and_writes = || {
	var $count = 0
	add_one = || {
		$count = $count + 1
		$count
	}
	(add_one, $count)
}
~~~
