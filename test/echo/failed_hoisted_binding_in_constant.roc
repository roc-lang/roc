# `pick("value")` never reads `x`, but declaring `x` crashes, so evaluating
# `constant` at compile time crashes before its `dbg`.
boom : Str -> Str
boom = |_| {
	crash "boom"
}

pick : Str -> Str
pick = |text| {
	x = boom("s")
	dbg text
	if text.is_empty() { x } else { text }
}

constant : Str
constant = pick("value")

main! = |_args| {
	echo!("before")
	echo!(constant)
	Ok({})
}
