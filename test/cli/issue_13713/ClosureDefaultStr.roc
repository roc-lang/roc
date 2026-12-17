# repro for https://github.com/roc-lang/roc/issues/13713
# An omitted closure default of a record built in a local function that
# captures its enclosing function's argument must run the default closure.
Opts := { suffix : (() -> Str) ?? (|| "!") }

shout = |s| {
	wrap = |_| {
		opts = Opts.{}
		Str.concat(s, (opts.suffix)())
	}
	wrap({})
}

expect shout("a") == "a!"
