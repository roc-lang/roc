# A method's own requirements decide its result type even where they are only
# partly known when it is called: the element of an empty list, the tags of an
# open row, a type the enclosing function leaves to its caller, and a literal
# that only its default decides. Each `ping` adds the method's result up over a
# recursion, so its requirements are derived from types at every step.
Empty := [E].{
	nil = |_| []
	ping = |t, n| if (n == 0) 0 else t.nil().len() + t.ping(n - 1)
}

Joined := [J].{
	nil = |_| []
	with_a = |t, list| t.cat(list, ["a"])
	cat = |_, a, b| a.concat(b)
	ping = |t, n| if (n == 0) 0 else t.with_a(t.nil()).len() + t.ping(n - 1)
}

Shade := [S].{
	first = |t, n| if (n == 1) Red else t.second(n)
	second = |_, n| if (n == 2) Blue else Green
	code = |_, color| match color {
		Red => 1.U64
		Blue => 2
		Green => 3
		_ => 4
	}
	ping = |t, n| if (n == 0) 0 else t.code(t.first(n)) + t.ping(n - 1)
}

Lookup := [L].{
	find = |t, x| t.go(x)
	go = |t, x| if (x == 0) Err(t.why()) else Ok(x)
	why = |_| NotFound
	ping = |t, n| if (n == 0) 0 else (
		match t.find(n) {
			Ok(k) => k
			Err(_) => 100
		}
	) + t.ping(n - 1)
}

Fields := [F].{
	base = |t| { x: t.one(), y: [] }
	one = |_| "one"
	ping = |t, n| if (n == 0) 0 else t.base().x.count_utf8_bytes() + t.base().y.len() + t.ping(n - 1)
}

Stop := [T].{
	val : Stop -> U64
	val = |_| 7
}

A := [A].{
	deep : A -> Stop
	deep = |_| Stop.T
	stops : A -> [Some(Stop), Nothing]
	stops = |_| Some(Stop.T)
}

Wrap(a) := [W(a)].{
	inner = |Wrap.W(x)| x.deep()
	ping = |w, n| if (n == 0) 0 else w.inner().val() + w.ping(n - 1)
}

Again(a) := [G(a)].{
	deep = |Again.G(x)| x.deep()
}

Pair(a) := [P(a)].{
	is_eq = |Pair.P(x), Pair.P(y)| x.is_eq(y)
	ping = |p, n| if (n == 0) 0 else (if ([p] == [p]) 1 else 100) + p.ping(n - 1)
}

Key := [K(U64)].{
	is_eq = |Key.K(a), Key.K(b)| Key.same(a, b)
	same = |a, b| a == b
}

in_scope = |x, n| Wrap.W(x).ping(n)

nested_in_scope = |x, n| in_scope(x, n) + Wrap.W(Again.G(x)).ping(n)

equal_in_scope = |x, n| Pair.P(x).ping(n)

Holder(b) := [I(b)].{
	stops = |Holder.I(x)| x.stops()
	is_eq : Holder(b), Holder(b) -> Bool
	is_eq = |_, _| True
}

Held(a) := [H(a)].{
	is_eq = |Held.H(x), _| match x.stops() {
		Some(s) => s.val() == 7
		Nothing => False
	}
}

Coin := [C].{
	code : Coin -> U64
	code = |_| 5
	stop = |_| Stop.T
}

Word := [W].{
	code : Word -> Str
	code = |_| "five!"
}

# `first` never looks at its argument, but the method it hands it to does.
Relay := [R].{
	last = |_, x| x.code()
	first = |t, x| t.last(x)
	coins = |t, n| if (n == 0) 0 else t.first(Coin.C) + t.coins(n - 1)
	words = |t, n| if (n == 0) 0 else t.first(Word.W).count_utf8_bytes() + t.words(n - 1)
}

# `last` waits for what `made` returns, which only `inner` determines.
Later := [Q].{
	inner = |_| Coin.C
	made = |t| t.inner()
	last = |_, x| x.stop()
	ping = |t, n| if (n == 0) 0 else t.last(t.made()).val() + t.ping(n - 1)
}

Literal := [I].{
	id = |_, x| x
	text = |t| t.id(5).to_str()
	relay = |t| t.text()
	size = |t| t.id(5).to_str().count_utf8_bytes()
	pick = |t| {
		x = 3
		if (x == t.size()) "same" else x.to_str()
	}
	other = |t, n| if (n == 0) 0 else t.relay().count_utf8_bytes() + t.other(n - 1)
	own = |t, n| if (n == 0) 0 else t.id(5).to_str().count_utf8_bytes() + t.own(n - 1)
	order = |t, n| if (n == 0) 0 else t.pick().count_utf8_bytes() + t.order(n - 1)
}

main! = |args| {
	n = args.len()
	echo!("empty ${Empty.E.ping(n).to_str()}\n")
	echo!("joined ${Joined.J.ping(n).to_str()}\n")
	echo!("tags ${Shade.S.ping(n + 1).to_str()}\n")
	echo!("errors ${Lookup.L.ping(n).to_str()}\n")
	echo!("fields ${Fields.F.ping(n).to_str()}\n")
	echo!("scope ${in_scope(A.A, n).to_str()}\n")
	echo!("nested scope ${nested_in_scope(A.A, n).to_str()}\n")
	echo!("scope equality ${equal_in_scope(Key.K(3), n).to_str()}\n")
	held = Held.H(Holder.I(A.A))
	echo!("generated equality ${Str.inspect({ held, n } == { held, n })}\n")
	echo!("relayed ${Relay.R.coins(n).to_str()} ${Relay.R.words(n).to_str()}\n")
	echo!("later ${Later.Q.ping(n).to_str()}\n")
	echo!("literal ${Literal.I.other(n).to_str()}\n")
	echo!("own literal ${Literal.I.own(n).to_str()}\n")
	echo!("literal order ${Literal.I.order(n).to_str()}\n")
	Ok({})
}
