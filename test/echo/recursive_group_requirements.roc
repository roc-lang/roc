## Mutually recursive functions share what each requires of the types they pass
## one another: whichever one is called, structural codecs, method calls and
## literals behave as they do in functions that are not recursive.

# Every type reaches the encoded values.
encode_both = |n, a, b| if (n == 0) Json.to_str({ a, b }) else encode_other(n - 1, a, b)

encode_other = |n, a, b| if (n == 0) "other" else encode_both(n - 1, a, b)

# The recursive reference is a value.
pick = || encode_pair

encode_pair = |a, b| {
	_ = pick
	Json.to_str((a, b))
}

# `relay` takes no value of its own to encode: its literals are what `encode_v` gets.
encode_v = |n, v| if (n == 0) Json.to_str({ v: v }) else relay(n - 1)

relay = |n| encode_v(n, 41)

# The requirements of the last function reach the first through all the others.
ring_a = |n, v| if (n == 0) Json.to_str((v, "end")) else ring_b(n - 1)

ring_b = |n| ring_c(n)

ring_c = |n| if (n == 100) ring_b(0) else ring_a(n, 12)

# An annotated member is instantiated, and its own body shares.
annotated : U64 -> Str
annotated = |n| annotated_show(n, 7)

annotated_show = |n, v| if (n == 0) Json.to_str({ v: v }) else annotated(n - 1)

# An annotated member used at another type shares the types its annotation does not mention.
encode_at : a, U64 -> Str where [a.Json.Encodable([])]
encode_at = |x, n| encode_both_at(x, 7, n)

encode_both_at = |x, y, n| if (n == 0) Json.to_str({ x, y }) else encode_at("s", n - 1)

# A method call checked before the method's own group.
call_early = |n| {
	early = Early.Early
	early.encode(n)
}

Early := [Early].{
	encode : Early, U64 -> Str
	encode = |_early, n| encode_early(n, 8)
}

encode_early = |n, v| if (n == 0) Json.to_str({ v: v }) else Early.Early.encode(n - 1)

# Through local names and local functions.
encode_local = |n, v| {
	go = |k| if (k == 0) Json.to_str({ v: v }) else local_relay(k - 1)
	go(n)
}

local_relay = |n| {
	_unused = encode_local
	used = encode_local
	again = used
	inner = |k| again(k, 3)
	inner(n)
}

# A mention is no use.
mention_encode = |n, v| if (n == 0) Json.to_str({ v: v }) else mention(n - 1)

mention = |n| {
	_ = mention_encode
	_g = mention_encode
	"mentioned ${n.to_str()}"
}

# A method call is a reference too.
Hop := [Hop].{
	hop = |_hop, n| encode_hop(n, 5)
}

encode_hop = |n, v| if (n == 0) Json.to_str({ v: v }) else Hop.Hop.hop(n - 1)

# Methods that call each other on a value, each encoding a type they share.
Turn := [Turn].{
	left = |Turn.Turn, n, x| if (n == 0) Json.to_str({ left: x }) else Turn.Turn.right(n - 1, x)
	right = |Turn.Turn, n, x| if (n == 0) Json.to_str({ right: x }) else Turn.Turn.left(n - 1, x)
}

# A local function that shares its enclosing function's types.
self_nested = |n, v| if (n == 0) v.to_str() else {
	inner = |k, w| self_nested(k, w)
	inner(n - 1, v)
}

# A codec that only a local function's reference back needs.
encode_nested = |n, v| {
	back = |k, w| encode_nested(k, w)
	if (n == 0) Json.to_str({ v: v }) else back(n - 1, v)
}

# Methods of a type declared in the body refer back too.
encode_method = |n, v| {
	Local := [Local].{
		back = |_local, k, w| encode_method(k, w)
	}
	if (n == 0) Json.to_str({ v: v }) else Local.Local.back(n - 1, v)
}

encode_method_out = |n, v| {
	Local := [Local].{
		out = |_local, k| method_relay(k)
	}
	if (n == 0) Json.to_str({ v: v }) else Local.Local.out(n - 1)
}

method_relay = |n| encode_method_out(n, 41)

# A structural codec calls a method of the group.
Tree := [Tree(U64)].{
	encoder_for = |encoding| |Tree.Tree(n), state| Str.encoder_for(encoding)(encode_tree(n, 41), state)
}

encode_tree = |n, v| if (n == 0) Json.to_str({ v: v }) else Json.to_str({ inner: Tree.Tree(n - 1) })

# An annotated member used at several other types, in a record whose own type it shares.
several = |m, w| if (m == 0) (w, "") else (w, "${encode_several(0, 2.U8)} ${encode_several(2, 7.I32)} ${encode_several(0, "s")}")

encode_several : U8, a -> Str where [a.Json.Encodable([])]
encode_several = |n, v| if (n == 0) Json.to_str({ x: several(0, 5).0, v: { inner: v } }) else encode_several(n - 1, [n])

# The same with two relations, one of them in a generic local function.
several_tuple = |m, w| if (m == 0) (w, "") else (w, "${encode_several_tuple(7.I32)} ${encode_several_tuple("s")}")

encode_several_tuple : a -> Str where [a.Json.Encodable([])]
encode_several_tuple = |v| {
	local = |z| Json.to_str((several_tuple(0, 5).0, v, z))
	"${local(1.U8)} ${local("z")} ${Json.to_str([(v, several_tuple(0, 5).0)])}"
}

# The definition reaches its other type through a local function, and through a local type's method.
several_local = |m, w| if (m == 0) (w, "") else (w, encode_several_local(1, 2.U8))

encode_several_local : U8, a -> Str where [a.Json.Encodable([])]
encode_several_local = |n, v| {
	again = |k| encode_several_local(k, 7.I32)
	if (n == 0) Json.to_str({ x: several_local(0, 5).0, v: v }) else again(0)
}

several_method = |m, w| if (m == 0) (w, "") else (w, encode_several_method(1, 2.U8))

encode_several_method : U8, a -> Str where [a.Json.Encodable([])]
encode_several_method = |n, v| {
	Local := [Local].{
		again = |_local| encode_several_method(0, 7.I32)
	}
	if (n == 0) Json.to_str({ x: several_method(0, 5).0, v: v }) else Local.Local.again()
}

# A generic name for an annotated member, and a generic local function around one,
# each used at two types that share a third.
encode_named : a, U64 -> Str where [a.Json.Encodable([])]
encode_named = |x, n| encode_named_both(x, 7, n)

encode_named_both = |x, y, n| {
	again = encode_named
	if (n == 0) Json.to_str({ x, y }) else if (n == 1) again("s", 0) else again(x, n - 2)
}

encode_inner : a, U64 -> Str where [a.Json.Encodable([])]
encode_inner = |x, n| encode_inner_both(x, 7, n)

encode_inner_both = |x, y, n| {
	inner = |z, k| encode_inner(z, k)
	if (n == 0) Json.to_str({ x, y }) else if (n == 1) inner("s", 0) else inner(x, n - 2)
}

# An annotated definition that uses itself at another type and leaves one to inference.
encode_hole : a, _, U64 -> Str where [a.Json.Encodable([])]
encode_hole = |x, y, n| if (n == 0) Json.to_str({ x, y }) else encode_hole("s", y, n - 1)

# An annotated method used at several types while the function it relies on is unfinished.
early_step = Step.Step.go(3.U8, 1)

Step := [Step].{
	go : Step, a, U64 -> Str where [a.to_str : a -> Str]
	go = |_step, x, n| step_show(x, n)
	other = |_step, n| Step.go(Step.Step, "v", n)
}

step_show = |x, n| if (n == 0) x.to_str() else if (n == 5) Step.Step.other(0) else Step.Step.go(x, n - 1)

# A method of the shared type, and one from a where clause.
show = |n, a| if (n == 0) a.to_str() else show_relay(n - 1)

show_relay = |n| show(n, 41)

# A literal whose type nothing requires anything else of.
size = |n, a| if (n == 0) [a].len().to_str() else size_relay(n - 1)

size_relay = |n| size(n, 41)

inspected = |n, a| if (n == 0) Str.inspect(a) else inspected_relay(n - 1)

inspected_relay = |n| inspected(n, "text")

# A parsed record.
load = |n, s| if n == 0 {
	r : Try({ v : _ }, _)
	r = Json.parse(s)
	match r {
		Ok(x) => x.v
		Err(_) => 0
	}
} else reload(n - 1, s)

reload = |n, s| load(n, s) + 1

# A reference whose arguments are all constants still depends on the types of
# the definition it is in, so it never runs at compile time.
restart = |n, v| if (n == 0.U8) Json.to_str({ v: v }) else {
	again = restart_relay(0)
	if (again == "") "empty" else "${again} ${restart_relay(0)}"
}

restart_relay = |n| restart(n, 41)

Restart := [Restart].{
	go = |_restart| restart_method_relay(0)
	encoder_for = |encoding| |_restart, state| Str.encoder_for(encoding)(restart_method_relay(0), state)
}

restart_method = |n, v| if n == 0.U8 {
	Str.inspect(v)
} else if n == 1 {
	Restart.Restart.go()
} else {
	Json.to_str(Restart.Restart)
}

restart_method_relay = |n| restart_method(n, 41)

main! = |_| {
	echo!("${encode_both(2.U64, 1.U64, "x")}\n")
	echo!("${encode_other(1.U64, "y", 2.U8)}\n")
	echo!("${encode_other(0.U64, 1.U8, 2.U8)}\n")
	echo!("${pick()(1.U64, "x")}\n")
	echo!("${encode_pair("y", 2.U8)}\n")
	echo!("${relay(1.U64)}\n")
	echo!("${encode_v(1.U64, 3.U8)}\n")
	echo!("${encode_v(0.U64, 3.U8)}\n")
	echo!("${ring_b(1.U64)}\n")
	echo!("${ring_c(0.U64)}\n")
	echo!("${ring_a(2.U64, 3.U8)}\n")
	echo!("${annotated(1)}\n")
	echo!("${annotated_show(0, 3.U8)}\n")
	echo!("${encode_at(3.U8, 0)}\n")
	echo!("${encode_at(3.U8, 1)}\n")
	echo!("${encode_both_at(3.U8, 4.U8, 1)}\n")
	echo!("${call_early(1)}\n")
	echo!("${local_relay(1.U64)}\n")
	echo!("${encode_local(1.U64, 3.U8)}\n")
	echo!("${encode_local(0.U64, 3.U8)}\n")
	echo!("${mention_encode(1.U64, 1.U8)}\n")
	echo!("${mention_encode(0.U64, 1.U8)}\n")
	echo!("${mention(3.U64)}\n")
	echo!("${encode_hop(1.U64, 3.U8)}\n")
	echo!("${encode_hop(0.U64, 3.U8)}\n")
	echo!("${Turn.Turn.right(1.U64, "s")} ${Turn.Turn.right(2.U64, 3.U8)}\n")
	echo!("${self_nested(1.U64, 4.U8)}\n")
	echo!("${encode_nested(1.U64, "s")}\n")
	echo!("${encode_nested(0.U64, 3.U8)}\n")
	echo!("${encode_method(1.U64, "s")}\n")
	echo!("${encode_method(0.U64, 3.U8)}\n")
	echo!("${encode_method_out(1.U64, 3.U8)}\n")
	echo!("${encode_method_out(0.U64, 3.U8)}\n")
	echo!("${method_relay(1.U64)}\n")
	echo!("${encode_tree(0, 3.U8)}\n")
	echo!("${encode_tree(1, 3.U8)}\n")
	echo!("${several(1, 4.I64).1}\n")
	echo!("${encode_several(0, 3.U8)} ${encode_several(1, "t")}\n")
	echo!("${several_tuple(1, 4.I64).1}\n")
	echo!("${several_local(1, 4.I64).1} ${encode_several_local(0, "s")}\n")
	echo!("${several_method(1, 4.I64).1} ${encode_several_method(0, "s")}\n")
	echo!("${encode_named(3.U8, 0)} ${encode_named(3.U8, 1)} ${encode_named(3.U8, 2)}\n")
	echo!("${encode_named_both(3.U8, 4.U8, 1)}\n")
	echo!("${encode_inner(3.U8, 0)} ${encode_inner(3.U8, 1)} ${encode_inner(3.U8, 2)}\n")
	echo!("${encode_inner_both(3.U8, 4.U8, 1)}\n")
	echo!("${encode_hole(3.U8, 4.U8, 0)} ${encode_hole(3.U8, 4.U8, 1)}\n")
	echo!("${early_step} ${step_show(3.U8, 1)} ${step_show(3.U8, 5)} ${Step.Step.go(7.U16, 6)}\n")
	echo!("${show_relay(1.U64)}\n")
	echo!("${show(0.U64, 9.U8)}\n")
	echo!("${size_relay(1.U64)}\n")
	echo!("${size(0.U64, 9.U8)}\n")
	echo!("${inspected_relay(1.U64)}\n")
	echo!("${inspected(0.U64, "other")}\n")
	echo!("${restart(0, 3.U8)} ${restart(1, 3.U8)} ${restart_relay(1)}\n")
	echo!("${restart_method(0, 3.U8)} ${restart_method(1, 3.U8)} ${restart_method(2, 3.U8)} ${restart_method_relay(1)}\n")
	x : U64
	x = reload(2, "{\"v\":4}")
	echo!("${x.to_str()}\n")
	Ok({})
}
