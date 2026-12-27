# Each method go below is a function by another name, and that function calls
# the go of a value whose type holds a union only a match has closed

code = |c| match c {
	Red => 1.U8
	Blue => 2.U8
}

through_step : a, U8 -> Str where [a.step : a -> b, b.go : b, U8 -> Str]
through_step = |x, n| if (n == 0) "done" else x.step().go(n - 1)

Bound(p) := { v : p, k : U8 }.{
	step = |b| {
		c = if (b.k > 1) Red else Blue
		Bound.({ v: c, k: code(c) })
	}
	go : Bound(p), U8 -> Str
	go = through_step
}

expect Bound.({ v: "x", k: 1 }).go(3) == "done"
expect Str.inspect(Bound.({ v: "x", k: 1 }).step().step().v) == "Red"

# Two such methods that call each other
serve : a, U8 -> Str where [a.turn : a -> b, b.pong : b, U8 -> Str]
serve = |x, n| if (n == 0) "ping" else x.turn().pong(n - 1)

answer : a, U8 -> Str where [a.back : a -> b, b.ping : b, U8 -> Str]
answer = |x, n| if (n == 0) "pong" else x.back().ping(n - 1)

Game(p) := { v : p, k : U8 }.{
	turn = |g| {
		c = if (g.k == 1) Red else Blue
		Game.({ v: c, k: code(c) })
	}
	back = |g| {
		c = if (g.k == 1) Blue else Red
		Game.({ v: c, k: code(c) })
	}
	ping : Game(p), U8 -> Str
	ping = serve
	pong : Game(p), U8 -> Str
	pong = answer
}

expect Game.({ v: "a", k: 1 }).ping(3) == "pong"
expect Game.({ v: 4.U8, k: 1 }).ping(2) == "ping"

# The first value's own union is a nominal type, a different one in each use
Paint := [Red, Blue].{
	to_inspect = |_| "a paint"
}

Light := [Red, Blue].{
	to_inspect = |_| "a light"
}

Holder(p) := { f : p -> U8, v : p }.{
	next = |h| if ((h.f)(h.v) == 1) Holder.({ f: code, v: Blue }) else Holder.({ f: code, v: Red })
	go : Holder(p), U8 -> Str
	go = through_next
}

through_next : a, U8 -> Str where [a.next : a -> b, b.go : b, U8 -> Str]
through_next = |x, n| if (n == 0) Str.inspect("end") else x.next().go(n - 1)

paint : Paint
paint = Red

light : Light
light = Blue

shown = |h, n| (h.go(n), Str.inspect(h.v))

expect shown(Holder.({ f: code, v: paint }), 3) == ("\"end\"", "a paint")
expect shown(Holder.({ f: code, v: light }), 2) == ("\"end\"", "a light")
