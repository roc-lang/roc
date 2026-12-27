# The destructure's evaluation crashed, so the report leads with the call it
# destructures (line 8), followed by the crash (line 4).
pair = |bool| {
	if (bool) crash "No pair"
	else (1.I64, 2.I64)
}

(a, b) = pair(True)

main! = |_| {
	_sum = a + b
	Ok({})
}
