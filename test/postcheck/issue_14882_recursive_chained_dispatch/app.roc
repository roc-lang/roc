app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/14882
# `ping` is unannotated and calls itself, and it calls `.val()` on the result of
# `inner`, whose own result comes from dispatching `.deep()`. Each of the `n`
# steps adds 7, so `probe(2)` is 14.
Stop := [S].{
	val : Stop -> U64
	val = |_| 7
}

A := [A].{
	deep : A -> Stop
	deep = |_| Stop.S
}

Wrap(a) := [W(a)].{
	inner = |Wrap.W(x)| x.deep()
	ping = |w, n| if n == 0 0 else w.inner().val() + w.ping(n - 1)
}

probe : U64 -> U64
probe = |n| Wrap.W(A.A).ping(n)
