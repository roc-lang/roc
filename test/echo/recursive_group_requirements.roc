## Mutually recursive functions share what each requires of the types they pass
## one another: whichever one is called, structural codecs, method calls and
## literals behave as they do in functions that are not recursive.

# Every type reaches the encoded values.
encode_both = |n, a, b| if n == 0 Json.to_str({ a, b }) else encode_other(n - 1, a, b)
encode_other = |n, a, b| if n == 0 "other" else encode_both(n - 1, a, b)

# The recursive reference is a value.
pick = || encode_pair
encode_pair = |a, b| {
	_ = pick
	Json.to_str((a, b))
}

# `relay` takes no value of its own to encode: its literals are what `encode_v` gets.
encode_v = |n, v| if n == 0 Json.to_str({ v: v }) else relay(n - 1)
relay = |n| encode_v(n, 41)

# The requirements of the last function reach the first through all the others.
ring_a = |n, v| if n == 0 Json.to_str((v, "end")) else ring_b(n - 1)
ring_b = |n| ring_c(n)
ring_c = |n| if n == 100 ring_b(0) else ring_a(n, 12)

# An annotated member is instantiated, and its own body shares.
annotated : U64 -> Str
annotated = |n| annotated_show(n, 7)
annotated_show = |n, v| if n == 0 Json.to_str({ v: v }) else annotated(n - 1)

# An annotated member used at another type shares the types its annotation does not mention.
encode_at : a, U64 -> Str where [a.Json.Encodable([])]
encode_at = |x, n| encode_both_at(x, 7, n)
encode_both_at = |x, y, n| if n == 0 Json.to_str({ x, y }) else encode_at("s", n - 1)

# A method call checked before the method's own group.
call_early = |n| {
	early = Early.Early
	early.encode(n)
}
Early := [Early].{
	encode : Early, U64 -> Str
	encode = |_early, n| encode_early(n, 8)
}
encode_early = |n, v| if n == 0 Json.to_str({ v: v }) else Early.Early.encode(n - 1)

# Through local names and local functions.
encode_local = |n, v| {
	go = |k| if k == 0 Json.to_str({ v: v }) else local_relay(k - 1)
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
mention_encode = |n, v| if n == 0 Json.to_str({ v: v }) else mention(n - 1)
mention = |n| {
	_ = mention_encode
	_g = mention_encode
	"mentioned ${n.to_str()}"
}

# A method call is a reference too.
Hop := [Hop].{
	hop = |_hop, n| encode_hop(n, 5)
}
encode_hop = |n, v| if n == 0 Json.to_str({ v: v }) else Hop.Hop.hop(n - 1)

# A local function that shares its enclosing function's types.
self_nested = |n, v| if n == 0 v.to_str() else {
	inner = |k, w| self_nested(k, w)
	inner(n - 1, v)
}

# A method of the shared type, and one from a where clause.
show = |n, a| if n == 0 a.to_str() else show_relay(n - 1)
show_relay = |n| show(n, 41)

# A literal whose type nothing requires anything else of.
size = |n, a| if n == 0 [a].len().to_str() else size_relay(n - 1)
size_relay = |n| size(n, 41)

inspected = |n, a| if n == 0 Str.inspect(a) else inspected_relay(n - 1)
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
	echo!("${self_nested(1.U64, 4.U8)}\n")
	echo!("${show_relay(1.U64)}\n")
	echo!("${show(0.U64, 9.U8)}\n")
	echo!("${size_relay(1.U64)}\n")
	echo!("${size(0.U64, 9.U8)}\n")
	echo!("${inspected_relay(1.U64)}\n")
	echo!("${inspected(0.U64, "other")}\n")
	x : U64
	x = reload(2, "{\"v\":4}")
	echo!("${x.to_str()}\n")
	Ok({})
}
