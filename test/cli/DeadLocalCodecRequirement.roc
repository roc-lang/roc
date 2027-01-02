# A local function whose codec requirement reaches the enclosing function's
# type variable leaves that function a relation each of its uses validates.
# Nothing in the enclosing body reads the relation's codec, so no caller builds
# one, whether the local function is called, never called, or nested in
# another.

import DeadLocalCodecRequirementLib as Lib

nested : a -> Try(Str, [])
	where [a.to_str : a -> Str]
nested = |x| {
	outer = |_| {
		_dead = |_| Lib.uncalled(x)
		inner = |_| Lib.called(x)
		inner({})
	}
	outer({})
}

both : a -> Try((Str, Str), [])
	where [a.to_str : a -> Str]
both = |x| {
	go = |_| Lib.encode_wrapped(x)
	Ok((go({})?, go(1.U8)?))
}

# A format with no type parameter whose encoder leaves its error type open.
Open := [Open].{
	rename_field = |_, name| name
	encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))

	encode_str : Str, U64 -> Try(U64, e)
	encode_str = |value, state| Ok(state + value.count_utf8_bytes())
}

encode_open : value -> Try(U64, [])
	where [value.encoder_for : Open -> (value, U64 -> Try(U64, []))]
encode_open = |v| {
	Shape : value
	Shape.encoder_for(Open.Open)(v, 0)
}

wrap_open : a -> Try(U64, [])
wrap_open = |x| {
	Inner := [In(a)].{
		encoder_for : Open -> (Inner, U64 -> Try(U64, []))
		encoder_for = |_format| |_value, state| Ok(state + 1)
	}
	name : Str
	name = "abc"
	encode_open({ inner: Inner.In(x), name })
}

open_error : a -> Try(U64, [])
open_error = |x| {
	go = |_| wrap_open(x)
	go({})
}

# Functions that call each other share what each requires of `x`. Neither of
# these reads the relation's codec.
ping = |n, x| {
	_go = |_| Lib.encode_wrapped(x)
	if n == 0 0.U64 else pong(n - 1, x)
}

pong = |n, x| ping(n, x) + 1

# `tick` reads it, so `tock` supplies it as well.
tick = |n, x| {
	go = |_| Lib.encode_wrapped(x)
	if n == 0 go({}) else tock(n - 1, x)
}

tock = |n, x| {
	_dead = |_| Lib.encode_wrapped(x)
	tick(n, x)
}

expect Lib.called(5.U64) == Ok("5")
expect Lib.called(-7.I8) == Ok("-7")
expect Lib.uncalled(5.U64) == 1
expect nested(5.U64) == Ok("5")
expect both(7.I32) == Ok(("7", "7"))
expect open_error(5.U64) == Ok(4)
expect open_error("text") == Ok(4)
expect ping(2.U64, 5.U64) == 2
expect pong(2.U64, 5.U64) == 3
expect tick(3.U64, 5.U64) == Ok("5")
expect tock(3.U64, -7.I8) == Ok("-7")

main! = |_args| {
	echo!(Str.inspect(nested(5.U64)))
	Ok({})
}
