# Each handler captures the previous one twice, once in each of its functions,
# so the paths to the first handler double with every name.
Handler : { matches : Str -> Bool, run : Str -> Str }

route : Str -> Handler
route = |name| { matches: |path| path == name, run: |path| "${name}: ${path}" }

or_else : Handler, Handler -> Handler
or_else = |a, b| {
	matches: |path| (b.matches)(path) or (a.matches)(path),
	run: |path| if (b.matches)(path) (b.run)(path) else (a.run)(path),
}

names : List(Str)
names = [
	"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8", "r9",
	"r10", "r11", "r12", "r13", "r14", "r15", "r16", "r17", "r18", "r19",
	"r20", "r21", "r22", "r23", "r24", "r25", "r26", "r27", "r28", "r29",
	"r30", "r31", "r32", "r33", "r34", "r35", "r36", "r37", "r38", "r39",
]

routes : Handler
routes = List.fold(names, route("home"), |acc, name| or_else(acc, route(name)))

# Constants that are themselves functions sharing captures.
is_route : Str -> Bool
is_route = routes.matches

answer : Str -> Str
answer = List.fold(names, route("home"), |acc, name| or_else(acc, route(name))).run

expect (routes.run)("home") == "home: home"

expect is_route("r5") and !is_route("missing")

expect answer("r17") == "r17: r17"

expect (routes.run)("r17") == "r17: r17"

expect (routes.matches)("r39")

expect !(routes.matches)("missing")

main! = |args| {
	path = if args.len() > 100 "r1" else "r20"
	echo!((routes.run)(path))
	echo!("${answer(path)} ${Str.inspect(is_route(path))}")
	Ok({})
}
