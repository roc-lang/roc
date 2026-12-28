# Reaches a method through a where-clause dictionary, which the function
# value it returns captures.
Applier :: {}.{
	make_applier : a -> (U64 -> U64) where [a.m : a, U64 -> U64]
	make_applier = |v| |x| v.m(x)
}
