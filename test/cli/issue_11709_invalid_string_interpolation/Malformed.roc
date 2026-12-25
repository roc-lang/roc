# Each value's expression contains the reserved word `exposing` where an
# expression should be. The parser reports each one exactly once; the
# surrounding expressions keep their shape instead of dropping the broken part.
Malformed := [].{
	list = [exposing]
	call = Str.concat("a", exposing)
	sum = 1 + exposing
	bare = exposing
	record = { a: exposing }
	guard = match 1 {
		1 if exposing => 2
		_ => 3
	}
}
