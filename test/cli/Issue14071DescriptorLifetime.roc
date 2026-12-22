# repro for https://github.com/roc-lang/roc/issues/14071
# A generic function's fold closure captures values whose type descriptors stay
# readable until the captures are released, after the fold returns. Both steps
# find the value in the set, so the count is 2.
Issue14071DescriptorLifetime := {}

Boxed(a) := { val : a }.{
	is_eq : Boxed(a), Boxed(a) -> Bool
	is_eq = |_, _| Bool.True

	to_hash : Boxed(a), Hasher -> Hasher where [a.to_hash : a, Hasher -> Hasher]
	to_hash = |b, h| b.val.to_hash(h)
}

agreements : a, a -> U64 where [a.to_hash : a, Hasher -> Hasher, a.is_eq : a, a -> Bool]
agreements = |x, y|
	[0.U64, 1].fold(
		0.U64,
		|acc, _| {
			p1 : Boxed(a)
			p1 = { val: x }
			p2 : Boxed(a)
			p2 = { val: y }
			if Set.single(p1).contains(p2) acc + 1 else acc
		},
	)

expect agreements(1.U8, 1.U8) == 2
