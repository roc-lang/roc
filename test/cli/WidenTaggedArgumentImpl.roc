## Functions that return an argument, or another value whose union is closed,
## inside a tag of a result union that can take more tags. Each is called
## where the payload's union has one more tag. Only the result reaches the
## caller's union; the argument keeps its own (design.md "Closed Result Rows At
## Template Boundaries").
WidenTaggedArgumentImpl := {}

Paint := [Red, Blue].{
	to_inspect : Paint -> Str
	to_inspect = |p| match p {
		Red => "paint red"
		Blue => "paint blue"
	}
}

code = |c| match c {
	Red => 1.U64
	Blue => 2.U64
}

same : [Red, Blue], [Red, Blue] -> U64
same = |a, b| if a == b {
	1
} else {
	0
}

# The argument in every branch.
wrap = |c| match c {
	Red => One(c)
	Blue => One(c)
}

# The argument in one branch, another tag in the other.
wrap_or = |c| if same(c, c) == 1 {
	One(c)
} else {
	Two
}

# Two payloads, one of which the caller does not widen.
pair = |c, d| if code(c) > code(d) {
	Both(c, d)
} else {
	Both(c, d)
}

# Under two tags.
deep = |c| if code(c) == 3 {
	Outer(Empty)
} else {
	Outer(Inner(c))
}

# Recursive, and matching on its own result.
walk = |c, n| {
	m = code(c)
	if n == 0 {
		One(c)
	} else {
		next = if m == 1 {
			Blue
		} else {
			Red
		}
		match walk(next, n - 1) {
			One(got) => if code(got) == 1 {
				One(got)
			} else {
				walk(got, 0)
			}
		}
	}
}

# With an early return.
early = |c| {
	if code(c) == 1 {
		return One(c)
	}
	Two
}

# The result's union is also an argument's.
either = |r, c| if code(c) == 1 {
	r
} else {
	One(c)
}

# The argument at any type, in an open union and in one a match closed.
tagged = |c| One(c)

closed = |c| {
	r = Outer(Inner(c))
	match r {
		Outer(Inner(_)) => r
	}
}

# The matched argument itself.
keep = |c| match c {
	Red => c
	Blue => c
}

# Through another such function.
through = |c| wrap(c)

# A method.
Held := { kept : [Red, Blue] }.{
	status = |self| wrap_or(self.kept)
}

wide_wrap : [Red, Blue] -> [One([Red, Blue, Green])]
wide_wrap = |c| wrap(c)

wide_more : [Red, Blue] -> [One([Red, Blue, Green]), Three(U64)]
wide_more = |c| wrap(c)

wide_or : [Red, Blue] -> [One([Red, Blue, Green]), Two]
wide_or = |c| wrap_or(c)

wide_pair : [Red, Blue], [Red, Blue] -> [Both([Red, Blue, Green], [Red, Blue])]
wide_pair = |c, d| pair(c, d)

wide_deep : [Red, Blue] -> [Outer([Empty, Inner([Red, Blue, Green])])]
wide_deep = |c| deep(c)

wide_deep_more : [Red, Blue] -> [Outer([Empty, Inner([Red, Blue, Green]), More]), Other]
wide_deep_more = |c| deep(c)

wide_walk : [Red, Blue], U64 -> [One([Red, Blue, Green]), Three(U64)]
wide_walk = |c, n| walk(c, n)

wide_early : [Red, Blue] -> [One([Red, Blue, Green]), Three(U64), Two]
wide_early = |c| early(c)

wide_either : [One([Red, Blue]), Two], [Red, Blue] -> [One([Red, Blue, Green]), Three(U64), Two]
wide_either = |r, c| either(r, c)

wide_tagged : [Red, Blue] -> [One([Red, Blue, Green]), Three(U64)]
wide_tagged = |c| tagged(c)

wide_closed : [Red, Blue] -> [Outer([Inner([Red, Blue, Green]), Other]), More]
wide_closed = |c| closed(c)

wide_through : [Red, Blue] -> [One([Red, Blue, Green]), Three(U64)]
wide_through = |c| through(c)

# The call is itself a payload of the tag that is returned.
wide_slot : [Red, Blue] -> [Out([One([Red, Blue, Green]), Three(U64)]), More]
wide_slot = |c| Out(wrap(c))

wide_slot_keep : [Red, Blue] -> [Out([Red, Blue, Green])]
wide_slot_keep = |c| Out(keep(c))

wide_slot_deep : [Red, Blue] -> [Out([In([One([Red, Blue, Green])]), More])]
wide_slot_deep = |c| Out(In(wrap(c)))

wide_slot_try : [Red, Blue] -> Try([One([Red, Blue, Green])], [Bad])
wide_slot_try = |c| Ok(wrap(c))

wide_slot_method : Held -> [Out([One([Red, Blue, Green]), Two])]
wide_slot_method = |h| Out(h.status())

wide_slot_local : [Red, Blue] -> [Out([One([Red, Blue, Green])])]
wide_slot_local = |c| {
	local = |x| wrap(x)
	Out(local(c))
}

describe : a -> [One([Red, Blue, Green]), Three(U64), Two] where [a.status : a -> [One([Red, Blue]), Two]]
describe = |x| x.status()

direct_status : Held -> [One([Red, Blue, Green]), Three(U64), Two]
direct_status = |x| x.status()

show : [One([Red, Blue, Green]), Three(U64), Two] -> Str
show = |r| match r {
	One(Red) => "One(Red)"
	One(Blue) => "One(Blue)"
	One(Green) => "One(Green)"
	Three(n) => "Three(${n.to_str()})"
	Two => "Two"
}

# A local function returns a value it captured.
captured = |c| {
	n = code(c)
	wide : U64 -> [One([Red, Blue, Green]), Three(U64), Two]
	wide = |_| wrap(c)
	"${n.to_str()} ${show(wide(1))} ${Str.inspect(c)}"
}

held : Held
held = { kept: Blue }

paint : Paint
paint = Blue

expect Str.inspect(wide_wrap(Blue)) == "One(Blue)"

expect show(wide_more(Red)) == "One(Red)"

expect Str.inspect(wide_or(Blue)) == "One(Blue)"

expect Str.inspect(wide_pair(Red, Blue)) == "Both(Red, Blue)"

expect Str.inspect(wide_deep(Blue)) == "Outer(Inner(Blue))"

expect Str.inspect(wide_deep_more(Blue)) == "Outer(Inner(Blue))"

expect show(wide_walk(Blue, 0)) == "One(Blue)"

expect show(wide_walk(Red, 3)) == "One(Blue)"

expect show(wide_early(Red)) == "One(Red)"

expect show(wide_early(Blue)) == "Two"

expect show(wide_either(Two, Blue)) == "One(Blue)"

expect show(wide_either(One(Blue), Red)) == "One(Blue)"

expect Str.inspect(wide_tagged(Blue)) == "One(Blue)"

expect Str.inspect(wide_closed(Blue)) == "Outer(Inner(Blue))"

expect show(wide_through(Blue)) == "One(Blue)"

expect show(direct_status(held)) == "One(Blue)"

expect show(describe(held)) == "One(Blue)"

expect Str.inspect(wide_slot(Blue)) == "Out(One(Blue))"

expect Str.inspect(wide_slot_keep(Blue)) == "Out(Blue)"

expect Str.inspect(wide_slot_deep(Blue)) == "Out(In(One(Blue)))"

expect Str.inspect(wide_slot_try(Blue)) == "Ok(One(Blue))"

expect Str.inspect(wide_slot_method(held)) == "Out(One(Blue))"

expect Str.inspect(wide_slot_local(Blue)) == "Out(One(Blue))"

# The same functions at a nominal type, beside the wider uses.
expect Str.inspect(wrap(paint)) == "One(paint blue)"

expect Str.inspect(deep(paint)) == "Outer(Inner(paint blue))"

expect captured(Red) == "1 One(Red) Red"

expect captured(paint) == "2 One(Blue) paint blue"
