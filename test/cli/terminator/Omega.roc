Omega := [Wrap(Omega -> U64)].{
	apply : Omega -> U64
	apply = |Wrap(f)| f(Wrap(f))

	diverge : () -> U64
	diverge = || apply(Wrap(apply))
}

Consumer(a) := [Consume(a -> U64)]

Alias(a) : Consumer(a)

Hidden := [Hide(Alias(Hidden))]

First := [Next(Second)]

Second := [Back((First -> U64) -> U64)]
