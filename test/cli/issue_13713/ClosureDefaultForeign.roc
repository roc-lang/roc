# repro for https://github.com/roc-lang/roc/issues/13713
# Closure defaults declared in another module, materialized inside a local
# function that captures its enclosing function's argument.
ClosureDefaultForeign :: [].{}

import OptsDep

add = |s| {
	wrap = |_| {
		opts = OptsDep.{}
		Str.concat(s, (opts.f)(4).to_str())
	}
	wrap({})
}

add_twice = |s| {
	wrap = |_| {
		opts = OptsDep.{}
		Str.concat(s, (opts.g)(4).to_str())
	}
	wrap({})
}

expect add("a") == "a5"
expect add_twice("a") == "a6"
