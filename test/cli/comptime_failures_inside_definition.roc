# Each definition fails in its own source, so each report shows the failure
# alone, without a second snippet.
crashed = if (1.I64 == 1) crash "In a definition" else 1.I64

own_function = (|x| if (x == 1.I64) crash "In its own function" else x)(1)

(a, b) = if (is_one(1)) (crash "In a destructure") else (1.I64, 2.I64)

expected = {
	expect 1.I64 == 2
	3.I64
}

is_one : I64 -> Bool
is_one = |n| n == 1

main! = |_| {
	_sum = crashed + own_function + a + b + expected
	Ok({})
}
