# A method that is a callable binding: its value is a lambda written in the
# binding's own body, whose owner is the binding's entry wrapper.
Foo := [F].{
	base : U64
	base = 30

	m : Foo, U64 -> U64
	m = {
		k = base + 1
		|_self, x| x + k
	}
}
