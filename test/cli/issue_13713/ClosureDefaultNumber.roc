# repro for https://github.com/roc-lang/roc/issues/13713
# An omitted closure default of a record built in a local function that
# captures its enclosing function's argument must run the default closure.
Opts := { f : (U8 -> U8) ?? (|n| n + 1) }

add = |s| {
	wrap = |_| {
		opts = Opts.{}
		Str.concat(s, (opts.f)(4).to_str())
	}
	wrap({})
}

expect add("a") == "a5"
