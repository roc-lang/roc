platform "glue-mutually-recursive-generics"
	requires {
		unused : {} -> {}
	}
	exposes [Types]
	packages {}
	provides {
		"take_a": take_a,
		"take_s": take_s,
	}
	targets: {}

import Types

take_a : Types.A(U64, Str) -> U64
take_a = |_| 0

take_s : Types.S(U64, Str) -> U64
take_s = |_| 0
