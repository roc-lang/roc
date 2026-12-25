app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each handler's functions capture the functions of the handler before it, so
# the store reaches every earlier function on many paths. A call through the
# constant record, through a constant that is itself one of its functions, and
# through a closure that a stored function builds when it is called all read the
# captured functions as stored data, and none allocates.
Handler : { matches : Str -> Bool, steps : U64 -> (Str -> U64) }

route : Str -> Handler
route = |name| {
	matches: |path| path == name,
	steps: |base| |path| if (path == name) base else base + 1000,
}

or_else : Handler, Handler -> Handler
or_else = |a, b| {
	matches: |path| (b.matches)(path) or (a.matches)(path),
	steps: |base| |path| if (b.matches)(path) base else ((a.steps)(base + 1))(path),
}

names : List(Str)
names = ["r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8", "r9", "r10", "r11"]

routes : Handler
routes = List.fold(names, route("home"), |acc, name| or_else(acc, route(name)))

is_route : Str -> Bool
is_route = List.fold(names, route("home"), |acc, name| or_else(acc, route(name))).matches

steps_from_10 : Str -> U64
steps_from_10 = (routes.steps)(10)

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	path = if (n > 1000) "r3" else "home"
	missing = if (n > 1000) "r3" else "nope"

	before_record = Host.alloc_count!()
	found = (routes.matches)(path) and !(routes.matches)(missing)
	record_allocs = Host.alloc_count!() - before_record

	before_function = Host.alloc_count!()
	also_found = is_route(path) and !is_route(missing)
	function_allocs = Host.alloc_count!() - before_function

	before_built = Host.alloc_count!()
	built = ((routes.steps)(n))(path) - n
	built_allocs = Host.alloc_count!() - before_built

	before_partial = Host.alloc_count!()
	partial = steps_from_10(missing)
	partial_allocs = Host.alloc_count!() - before_partial

	"values: ${Str.inspect(found)} ${Str.inspect(also_found)} ${built.to_str()} ${partial.to_str()}, allocations: ${record_allocs.to_str()} ${function_allocs.to_str()} ${built_allocs.to_str()} ${partial_allocs.to_str()}"
}
