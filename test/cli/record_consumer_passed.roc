# Fixture for the record consumer copy check
# (repro for https://github.com/roc-lang/roc/issues/13318).
#
# `run` threads a 288-byte record through every iteration. This fixture
# passes `use` into `advance`, which calls it on the record;
# test/cli/record_consumer_applied.roc is the same program written the other way.
# ci/check_record_consumer_copies.sh runs both at two iteration counts and
# fails unless they copy the record equally often per iteration.
#
# This is a headerless app on the default platform. The seed, step and
# iteration count come from the command line, so nothing here is a constant
# the compiler can fold, and the result is printed so the record is built.

advance = |s, t, done| {
	if t < s.now { return Err(Backwards) }
	if t - s.now > 2 { return advance({ ..s, now: s.now + 2, bytes: s.bytes.set(0, 1)? }, t, done) }
	done({ ..s, now: t })
}

run = |s, step, n, sum| {
	if n == 0 { return Ok((s, sum)) }
	use = |a| Ok((a, sum.plus_wrap(a.now).plus_wrap(a.bytes.get(0)?.to_u64())))
	(next, val) = advance(s, s.now.plus_wrap(step), use)?
	run(next, step, n - 1, val)
}

main! = |args| {
	num = |i| U64.from_str(args.get(i)?)
	seed = num(0)?
	q = (seed, seed + 1, seed + 2, seed + 3)
	s = { now: seed, bytes: [seed.to_u8_wrap()], pad: (q, q, q, q, q, q, q, q) }
	(step, n) = (num(1)?, num(2)?)
	result = run(s, step, n, seed)
	echo!(Str.inspect((result, s)))
	Ok({})
}
