# A call that `?` cannot return is a type error, and the rejected call produces
# no value. A valid use of the same function, widened to the same result type
# elsewhere in the program, still runs.
err_wrap = |c| match c {
	Red => Err(Wrapped(c))
	Blue => Err(Wrapped(c))
}

rejected : [Red, Blue] -> Try({}, [Wrapped([Red, Blue, Green]), Other])
rejected = |c| {
	err_wrap(c)?
	Ok({})
}

accepted : [Red, Blue] -> Try({}, [Wrapped([Red, Blue, Green]), Other])
accepted = |c| err_wrap(c)

either = |c| match c {
	Red => accepted(c)
	Blue => rejected(c)
}

expect Str.inspect(either(Red)) == "Err(Wrapped(Red))"

expect Str.inspect(accepted(Red)) == "Err(Wrapped(Red))"

expect Str.inspect(accepted(Blue)) == "Err(Wrapped(Blue))"
