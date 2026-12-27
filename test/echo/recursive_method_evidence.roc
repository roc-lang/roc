# Methods whose requirements lead back to themselves, where what the recursion
# needs is an encoder or a method a local type declares

# A bound function that calls the method bound to it
loop : a, U8 -> Str where [a.go : a, U8 -> Str, a.label : a -> Str]
loop = |x, n| if (n == 0) x.label() else x.go(n - 1)

Bound(a) := { v : a }.{
	label : Bound(a) -> Str where [a.to_str : a -> Str]
	label = |b| b.v.to_str()
	go : Bound(a), U8 -> Str where [a.to_str : a -> Str]
	go = loop
}

local_loop : t -> Str where [t.to_str : t -> Str]
local_loop = |v| {
	Local := { v : t }.{
		label : Local -> Str
		label = |l| l.v.to_str()
		go = loop
	}
	Local.({ v: v }).go(3)
}

# Two bound functions that call each other's methods
serve : a, U8 -> Str where [a.pong : a, U8 -> Str]
serve = |x, n| if (n == 0) "ping" else x.pong(n - 1)

answer : a, U8 -> Str where [a.ping : a, U8 -> Str]
answer = |x, n| if (n == 0) "pong" else x.ping(n - 1)

Game := { v : U8 }.{
	ping : Game, U8 -> Str
	ping = serve
	pong : Game, U8 -> Str
	pong = answer
}

# The recursion ends by encoding a payload
encode_loop = |x, n| if (n == 0) Json.to_str(x.val()) else x.go(n - 1)

Payload(b) := { v : b }.{
	val = |p| p.v
	go = encode_loop
}

Stepped(b) := { v : b }.{
	val = |s| s.v
	go = |s, n| if (n > 5) "big" else encode_loop(s, n)
}

# Methods that all call one another, each of which can end the recursion by
# encoding a payload
Ring(p) := { v : p }.{
	val = |r| r.v
	a = |x, n| if (n == 0) "a".concat(Json.to_str(x.val())) else "".concat(x.b(n - 1)).concat(x.c(n - 1)).concat(x.d(n - 1))
	b = |x, n| if (n == 0) "b".concat(Json.to_str(x.val())) else "".concat(x.a(n - 1)).concat(x.c(n - 1)).concat(x.d(n - 1))
	c = |x, n| if (n == 0) "c".concat(Json.to_str(x.val())) else "".concat(x.a(n - 1)).concat(x.b(n - 1)).concat(x.d(n - 1))
	d = |x, n| if (n == 0) "d".concat(Json.to_str(x.val())) else "".concat(x.a(n - 1)).concat(x.b(n - 1)).concat(x.c(n - 1))
}

# A local type's equality is a function that needs the type's other method
same_key : a, a -> Bool where [a.key : a -> k, k.is_eq : k, k -> Bool]
same_key = |x, y| x.key() == y.key()

local_equality : t, t -> Str where [t.is_eq : t, t -> Bool]
local_equality = |v, w| {
	Local := { v : t }.{
		key : Local -> t
		key = |l| l.v
		is_eq : Local, Local -> Bool
		is_eq = same_key
		same : Local, Local -> Bool
		same = same_key
	}
	l = Local.({ v: v })
	m = Local.({ v: w })
	"${Str.inspect(l == m)} ${Str.inspect([l] == [m])} ${Str.inspect(l.same(m))}"
}

main! = |_| {
	echo!("${Bound.({ v: 1.U8 }).go(3)} ${Bound.({ v: 1.5.Dec }).go(3)}\n")
	echo!("${local_loop(3.U8)} ${local_loop(4.5.Dec)}\n")
	echo!("${Game.({ v: 1 }).ping(3)} ${Game.({ v: 1 }).ping(2)}\n")
	echo!("${Payload.({ v: { a: 1.U8, b: "x" } }).go(3)} ${Payload.({ v: (1.5.Dec, "y") }).go(2)}\n")
	echo!("${Stepped.({ v: { a: 1.U8, b: "x" } }).go(3)} ${Stepped.({ v: (1.5.Dec, "y") }).go(2)}\n")
	echo!("${Ring.({ v: { p: 1.U8, q: "x" } }).a(1)} ${Ring.({ v: (1.5.Dec, "y") }).b(1)}\n")
	echo!("${local_equality(3.U8, 4)}, ${local_equality(4.5.Dec, 4.5)}\n")
	Ok({})
}
