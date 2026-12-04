RBMut(k) := [
	Empty,
	Node(RBMut(k)),
].{
	delA :RBMut(k)
	delA = |inner| match inner {
		RBMut.Node(x) => x->delB()
		Empty => Empty
	}
	delB : RBMut(k) -> RBMut(k)
	delB = |t| match t {
		RBMut.Nnde(inner) => inner->delA()
		_ => t
	}
}
