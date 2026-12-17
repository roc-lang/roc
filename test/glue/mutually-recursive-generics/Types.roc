Types := [].{
	## Each one reaches the other with a different instantiation, forwarding
	## one of its own formals back.
	A(a, b) := [ADone(a, b), GoB(Box(B(b, U8)))]

	B(x, y) := [BDone(x, y), GoA(Box(A(U8, x)))]

	## Reaches itself with its first formal in both positions.
	S(a, b) := [SDone(a, b), More(Box(S(a, a)))]
}
