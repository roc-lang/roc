# Every method calls all the others, so the number of paths through them grows
# with the factorial of their number.
T := [T].{
	a = |t, n| if n == 0 1 else t.b(n - 1) + t.c(n - 1) + t.d(n - 1) + t.e(n - 1) + t.f(n - 1)
	b = |t, n| if n == 0 2 else t.a(n - 1) + t.c(n - 1) + t.d(n - 1) + t.e(n - 1) + t.f(n - 1)
	c = |t, n| if n == 0 3 else t.a(n - 1) + t.b(n - 1) + t.d(n - 1) + t.e(n - 1) + t.f(n - 1)
	d = |t, n| if n == 0 4 else t.a(n - 1) + t.b(n - 1) + t.c(n - 1) + t.e(n - 1) + t.f(n - 1)
	e = |t, n| if n == 0 5 else t.a(n - 1) + t.b(n - 1) + t.c(n - 1) + t.d(n - 1) + t.f(n - 1)
	f = |t, n| if n == 0 6 else t.a(n - 1) + t.b(n - 1) + t.c(n - 1) + t.d(n - 1) + t.e(n - 1)
}

expect T.T.a(1.U64) == 20

expect T.T.a(2.U64) == 85

expect T.T.f(3.U64) == 435

main! = |_| {
	echo!(T.T.b(2.U64).to_str())
	Ok({})
}
