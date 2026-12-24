# The handlers alternate between two wrappers, so each wrapper's functions hold
# the other's and, through them, earlier functions of their own.
Handler : { matches : Str -> Bool, run : Str -> Str }

route : Str -> Handler
route = |name| { matches: |path| path == name, run: |path| "${name}: ${path}" }

or_else : Handler, Handler -> Handler
or_else = |a, b| {
	matches: |path| (b.matches)(path) or (a.matches)(path),
	run: |path| if (b.matches)(path) (b.run)(path) else (a.run)(path),
}

marked : Handler, Str -> Handler
marked = |inner, mark| {
	matches: |path| (inner.matches)(path) or path == mark,
	run: |path| if path == mark "marked ${mark}" else (inner.run)(path).concat(mark),
}

names : List(Str)
names = [
	"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8", "r9",
	"r10", "r11", "r12", "r13", "r14", "r15", "r16", "r17", "r18", "r19",
]

routes : Handler
routes = List.fold(names, route("home"), |acc, name| marked(or_else(acc, route(name)), "!${name}"))

## A function that holds no earlier function of its own.
plain : Handler
plain = or_else(route("a"), route("b"))

expect (routes.run)("r18") == "r18: r18!r18!r19"

expect (routes.run)("!r3") == "marked !r3!r4!r5!r6!r7!r8!r9!r10!r11!r12!r13!r14!r15!r16!r17!r18!r19"

expect (routes.matches)("!r0")

expect !(routes.matches)("missing")

expect (plain.run)("b") == "b: b"

main! = |args| {
	path = if args.len() > 100 "r1" else "r17"
	echo!((routes.run)(path))
	echo!((plain.run)(path))
	Ok({})
}
