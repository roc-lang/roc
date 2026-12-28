# `checked_width` only fails its expect when given 100 or more, so the
# compile-time expect failure must be reported at `too_wide`, the definition
# whose evaluation failed it (line 10), followed by the expect (line 5).
checked_width = |w| {
	expect w < 100
	w
}

fine = checked_width(3)
too_wide = checked_width(200)

main! = |_| {
	Ok({})
}
