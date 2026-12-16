# A top-level destructuring of a polymorphic constant binds each name as a
# constant of its own: `a` and `b` are each read at their own wider unions,
# `c` is read at two different unions, and `x` and `y` keep the number and
# the tag of an unannotated pair.
v : ([B], [C])
v = (B, C)

(a, b) = v

w : ({}, [B])
w = ({}, B)

(_unit, c) = w

pair = (B, 0)

(x, y) = pair

show_ab : [A, B] -> Str
show_ab = |t|
	match t {
		A => "A"
		B => "B"
	}

show_bc : [B, C] -> Str
show_bc = |t|
	match t {
		B => "B"
		C => "C"
	}

main! = |_args| {
	echo!("${show_ab(a)} ${show_bc(b)} ${show_ab(c)} ${show_bc(c)}\n")
	echo!("${show_ab(x)} ${Str.inspect(y + 1.U8)}\n")
	Ok({})
}
