# repro for https://github.com/roc-lang/roc/issues/13713
# A closure default whose body has its own generic local function, used at
# two types, materialized inside a capturing local function.
Opts := {
	g : (U8 -> Str) ?? (|n| {
		twice = |h, x| h(h(x))
		Str.concat(twice(|t| Str.concat(t, "!"), "x"), twice(|y| y + 1, n).to_str())
	}),
}

shout = |s| {
	wrap = |_| {
		opts = Opts.{}
		Str.concat(s, (opts.g)(4))
	}
	wrap({})
}

expect shout("a") == "ax!!6"
