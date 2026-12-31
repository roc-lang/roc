## A method that calls itself and returns the errors of a chain of methods, two
## of which add the same error, returns that error once.

Walker := [Walker].{
	step = |_, n| if n == 9.U64 Err(AtLimit) else Ok(n)

	twice = |w, n| {
		m = w.step(n)?
		if m == 8 Err(NearLimit) else Ok(m)
	}
	thrice = |w, n| {
		m = w.twice(n)?
		if m == 7 Err(NearLimit) else Ok(m)
	}
	walk = |w, n| if n > 90 w.walk(n - 50) else w.thrice(n)
}

main! = |_| {
	for n in [1, 95, 7, 8, 9] { echo!("${Str.inspect(Walker.Walker.walk(n))}\n") }
	Ok({})
}
