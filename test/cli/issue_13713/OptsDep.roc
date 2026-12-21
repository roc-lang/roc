## Dependency module for ClosureDefaultForeign.roc: declares closure defaults
## that a consuming module materializes inside a capturing local function.
OptsDep := {
	f : (U8 -> U8) ?? (|n| n + 1),
	g : (U8 -> U8) ?? (|n| {
		twice = |h, x| h(h(x))
		twice(|y| y + 1, n)
	}),
}.{}
