# A helper that hands the record it gets back when it fails, called in a loop
# that then keeps the record as it was.
Pair : { a : List(U64), b : List(U64) }

State : { pair : Pair, n : U64 }

push : Pair, U64 -> Try(List(U64), [Full])
push = |pair, x| if x > 1000000 Err(Full) else if x == 999999 push(pair, x + 1) else Ok(pair.a.append(x))

step : State, U64 -> State
step = |s, k| if k == 0 s else {
	next = match push(s.pair, k) {
		Ok(a) => { ..s, pair: { ..s.pair, a } }
		Err(_) => s
	}
	step(next, k - 1)
}

main! = |args| {
	end = step({ pair: { a: [], b: [1] }, n: 1 }, (args.len() + 1) * 20000)
	echo!("${end.pair.a.len().to_str()} ${end.pair.b.len().to_str()} ${end.n.to_str()}")
	Ok({})
}
