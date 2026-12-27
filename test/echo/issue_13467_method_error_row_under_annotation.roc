# An unannotated function propagates a method call's or a callback's error
# with `?`, and also returns a tag that error row can hold. An annotated local
# value or a closed annotated parameter then reads its result, and the method's
# or callback's own error row resolves only afterwards.
Source := { n : U64 }.{
	read : Source -> Try(U64, [Bad, Interrupted])
	read = |s| if s.n == 0 Err(Interrupted) else if s.n == 7 Err(Bad) else Ok(s.n)
}

check : U64 -> Try(U64, [Bad, Closed])
check = |n| if n == 5 Err(Closed) else if n == 6 Err(Bad) else Ok(n)

run = |source| {
	m = source.read()?
	match check(m) {
		Ok(k) => Ok(k)
		Err(Bad) => Err(Bad)
		Err(Closed) => Err(Serve)
	}
}

describe : Try(U64, [Bad, Interrupted, Serve]) -> Str
describe = |ran|
	match ran {
		Ok(v) => v.to_str()
		Err(Bad) => "Bad"
		Err(Interrupted) => "Interrupted"
		Err(Serve) => "Serve"
	}

direct : Source -> Str
direct = |source| {
	ran : Try(U64, [Bad, Interrupted, Serve])
	ran = run(source)
	describe(ran)
}

either : Bool, Source -> Str
either = |flag, source| {
	ran : Try(U64, [Bad, Interrupted, Serve])
	ran = if flag source.read() else run(source)
	describe(ran)
}

closed_arg : Source -> Str
closed_arg = |source| describe(run(source))

run_cb = |f| {
	m = f({})?
	match check(m) {
		Ok(k) => Ok(k)
		Err(Bad) => Err(Bad)
		Err(Closed) => Err(Serve)
	}
}

closed_cb : U64 -> Str
closed_cb = |n| describe(run_cb(|{}| Source.{ n }.read()))

main! = |_args| {
	echo!(Str.join_with([0, 1, 5, 6, 7].map(|n| direct(Source.{ n })), " "))
	echo!(Str.join_with([0, 2, 5, 6, 7].map(|n| either(Bool.False, Source.{ n })), " "))
	echo!(Str.join_with([0, 3, 5, 7].map(|n| either(Bool.True, Source.{ n })), " "))
	echo!(Str.join_with([0, 1, 5, 6, 7].map(|n| closed_arg(Source.{ n })), " "))
	echo!(Str.join_with([0, 4, 5, 6, 7].map(closed_cb), " "))
	Ok({})
}
