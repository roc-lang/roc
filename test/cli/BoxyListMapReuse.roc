## A generic `List.map`, `List.keep_oks`, or `List.keep_errs` gives the same
## items whether it overwrites a unique input list or copies one.
BoxyListMapReuse := [].{}

long : U64 -> Str
long = |n| "a string long enough to need an allocation ${n.to_str()}"

numbers : U64 -> List(U64)
numbers = |n| List.with_capacity(8).append(n).append(n + 1).append(n + 2)

strings : U64 -> List(Str)
strings = |n| List.with_capacity(8).append(long(n)).append(long(n + 1)).append(long(n + 2))

# A unique list whose output items share the input's descriptor.
expect numbers(1).map(|n| n * 10) == [10, 20, 30]
expect strings(1).map(|s| s.concat("!")) == [long(1).concat("!"), long(2).concat("!"), long(3).concat("!")]

# Interchangeable descriptors of different types.
expect strings(1).map(|s| { name: s }) == [{ name: long(1) }, { name: long(2) }, { name: long(3) }]
expect numbers(1).map(|n| (n.to_u32_wrap(), 7.U32)) == [(1, 7), (2, 7), (3, 7)]

# Descriptors of different sizes, and of refcounted and plain items.
expect numbers(1).map(long) == [long(1), long(2), long(3)]
expect strings(1).map(|s| s.count_utf8_bytes()) == [44, 44, 44]
expect strings(1).map(|_| { a: 1.U64, b: 2.U64, c: 3.U64 }) == List.repeat({ a: 1, b: 2, c: 3 }, 3)

# A list that is still in use keeps its items.
expect {
	items = strings(1)
	changed = items.map(|s| s.concat("!"))
	items == strings(1) and changed != items
}

# A slice keeps the items outside it.
expect {
	items = strings(1)
	items.drop_first(1).map(|s| s.concat("!")) == [long(2).concat("!"), long(3).concat("!")] and items == strings(1)
}

# A dropped result releases the items it was given.
expect strings(1).keep_oks(|s| if s == long(2) Err(s) else Ok(s.concat("!"))) == [long(1).concat("!"), long(3).concat("!")]
expect strings(1).keep_errs(|s| if s == long(2) Err(s.concat("!")) else Ok(s)) == [long(2).concat("!")]
