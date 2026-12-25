# A method whose result type is whatever another method returns leaves that type
# out of its own signature: `inner` returns what its field's `deep` returns.
# Calling a method on that result needs the type wherever the calling method's
# own requirements are derived from types: in a recursive method, in methods
# that call each other, and in the equality generated for a record that holds a
# type with its own `is_eq`.
Stop := [S].{
	val : Stop -> U64
	val = |_| 7
}

Mid := [M].{
	deep : Mid -> Stop
	deep = |_| Stop.S
}

A := [A].{
	deep : A -> Stop
	deep = |_| Stop.S
	next : A -> Mid
	next = |_| Mid.M
	same : A, b -> b
	same = |_, b| b
}

Nest(a) := [N(a)].{
	deep = |Nest.N(x)| x.deep()
}

Step(a) := [T(a)].{
	deep = |Step.T(x)| x.next().deep()
}

Wrap(a) := [W(a)].{
	inner = |Wrap.W(x)| x.deep()
	alone = |w, n| if (n == 0) 0 else w.inner().val() + w.alone(n - 1)
	ping = |w, n| if (n == 0) 0 else w.inner().val() + w.pong(n - 1)
	pong = |w, n| if (n == 0) 1 else w.inner().val() + w.ping(n - 1)
}

SameVal(a) := [V(a)].{
	is_eq = |SameVal.V(x), SameVal.V(y)| x.deep().val() == y.deep().val()
}

Literal(a) := [L(a)].{
	one = |Literal.L(x)| x.same(1)
}

SameLiteral(a) := [K(a)].{
	is_eq = |SameLiteral.K(x), SameLiteral.K(y)| x.one().to_str() == y.one().to_str()
}

main! = |args| {
	n = args.len()
	nested = Nest.N(Nest.N(Nest.N(A.A)))
	echo!("alone ${Wrap.W(A.A).alone(n).to_str()}\n")
	echo!("chained ${Wrap.W(Step.T(A.A)).alone(n).to_str()}\n")
	echo!("nested ${Wrap.W(nested).alone(n).to_str()}\n")
	echo!("mutual ${Wrap.W(A.A).ping(n + 1).to_str()}\n")
	echo!("equal ${Str.inspect({ v: SameVal.V(nested), n } == { v: SameVal.V(nested), n: args.len() })}\n")
	echo!("literal ${Str.inspect({ v: SameLiteral.K(Literal.L(A.A)), n } == { v: SameLiteral.K(Literal.L(A.A)), n: args.len() })}\n")
	Ok({})
}
