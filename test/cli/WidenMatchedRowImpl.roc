## Functions whose result row is also the row of an argument an exhaustive
## match closed. Each is called where one more tag is allowed. Only the result
## reaches the caller's union; the argument keeps its own (design.md "Closed
## Result Rows At Template Boundaries", "Uncommitted Tag Tails").
WidenMatchedRowImpl := {}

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

# The result is the matched argument.
keep = |c| {
	n = code(c)
	if n == 3 {
		Red
	} else {
		c
	}
}

# The result is an item of a list of matched values.
first = |items, other| {
	n = items.map(code).sum()
	match items.first() {
		Ok(item) => if n == 0 {
			other
		} else {
			item
		}
		Err(_) => other
	}
}

# The result is one of two matched arguments.
pick = |c, d| if code(c) > code(d) {
	c
} else {
	d
}

# Recursive, returning the matched argument.
walk = |c, n| {
	m = code(c)
	if n == 0 {
		c
	} else {
		walk(
			if m == 1 {
				Blue
			} else {
				Red
			},
			n - 1,
		)
	}
}

wide_keep : [Red, Blue] -> [Red, Blue, Green]
wide_keep = |c| keep(c)

wide_first : List([Red, Blue]) -> [Red, Blue, Green]
wide_first = |items| first(items, Blue)

wide_pick : [Red, Blue], [Red, Blue] -> [Red, Blue, Green]
wide_pick = |c, d| pick(c, d)

wide_walk : [Red, Blue], U64 -> [Red, Blue, Green]
wide_walk = |c, n| walk(c, n)

# The argument's row is still open where the call is written.
wide_made : Bool -> [Red, Blue, Green]
wide_made = |b| keep(
	if b {
		Red
	} else {
		Blue
	},
)

show : [Red, Blue, Green] -> Str
show = |c| match c {
	Red => "Red"
	Blue => "Blue"
	Green => "Green"
}

# A method whose result is its matched field, asked for a wider row.
Held := { kept : [Red, Blue] }.{
	status = |self| keep(self.kept)
}

describe : a -> [Red, Blue, Green] where [a.status : a -> [Red, Blue]]
describe = |x| x.status()

# A local function returns a value it captured, whose union only a use of
# the enclosing function decides.
captured = |c| {
	n = code(c)
	wide : U64 -> [Red, Blue, Green]
	wide = |_| keep(c)
	"${n.to_str()} ${show(wide(1))} ${Str.inspect(c)}"
}

# As above, beside a second union that a use can decide differently.
captured_pair = |c, d| {
	n = code(c) + code(d)
	wide : U64 -> [Red, Blue, Green]
	wide = |_| pick(d, d)
	"${n.to_str()} ${show(wide(1))} ${Str.inspect(c)} ${Str.inspect(d)}"
}

held : Held
held = { kept: Blue }

paint : Paint
paint = Blue

expect show(wide_keep(Red)) == "Red"

expect show(wide_first([Red, Blue])) == "Red"

expect show(wide_pick(Red, Blue)) == "Blue"

expect show(wide_walk(Red, 3)) == "Blue"

expect show(wide_made(False)) == "Blue"

expect show(describe(held)) == "Blue"

# The same functions at a nominal type, beside the wider uses.
expect Str.inspect(keep(paint)) == "paint blue"

expect Str.inspect(pick(paint, Red)) == "paint blue"

expect Str.inspect(walk(paint, 1)) == "paint red"

expect Str.inspect(first([paint], Red)) == "paint blue"

expect captured(Red) == "1 Red Red"

expect captured(paint) == "2 Blue paint blue"

expect captured_pair(paint, Red) == "3 Red paint blue Red"

expect captured_pair(Red, paint) == "3 Blue Red paint blue"
