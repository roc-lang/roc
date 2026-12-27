# A nominal type's row argument may repeat a tag or field its declaration
# already lists. The occurrences are one tag or field.

Letters(r) := [A(Str), C, ..r]
Fields(a, r) := { a : a, c : U64, ..r }
Inner(r) := [A, B, ..r]
Outer(r) := [In(Inner([A, ..r])), A, ..r]
Pair(a, r) := [One(a), ..r]

MoreLetters : [A(Str), D(U64, U64)]
MoreFields : { a : Str, b : U64 }

letter : Letters([B(Str), A(Str), D(U64, U64)]) -> Str
letter = |t| match t {
	A("x") => "ax"
	A(s) => s
	B(s) => s
	C => "c"
	D(n, _) => n.to_str()
}

held : [Hold(Letters(MoreLetters)), Not] -> Str
held = |h| match h {
	Hold(A(s)) => s
	Hold(C) => "c"
	Hold(D(_, n)) => n.to_str()
	Not => "not"
}

nested : Outer([A, B, C]) -> Str
nested = |t| match t {
	In(A) => "ia"
	In(B) => "ib"
	In(C) => "ic"
	A => "a"
	B => "b"
	C => "c"
}

fields : Fields(Str, MoreFields) -> Str
fields = |{ a, b, c }| "${a} ${b.to_str()} ${c.to_str()}"

with_field : a, U64 -> Fields(a, { a : a, b : U64 })
with_field = |a, b| { a, b, c: 3 }

first : Fields(a, { a : a, b : U64 }) -> a
first = |r| r.a

# The row argument is open here, and the declaration repeats its labels too.
open_letter : Letters([A(Str), B(U64), ..r]), Str -> Str
open_letter = |t, other| match t {
	A(s) => s
	B(n) => n.to_str()
	C => "c"
	_ => other
}

letters : Letters([D(U64), A(Str), B(U64)]) -> Letters([D(U64), A(Str), B(U64)])
letters = |t| t

open_fields : Fields(Str, { a : Str, b : U64, ..r }) -> Str
open_fields = |r| "${r.a} ${r.b.to_str()} ${r.c.to_str()}"

more_fields : Fields(Str, { a : Str, b : U64, d : U8 })
more_fields = { a: "a", b: 7, c: 3, d: 9 }

local : a, (a -> Str) -> Str
local = |x, show| {
	Local := [Held(Pair(a, [One(a), Two])), Empty]
	text : Local -> Str
	text = |l| match l {
		Held(One(v)) => show(v)
		Held(Two) => "two"
		Empty => "empty"
	}
	"${text(Held(One(x)))} ${text(Held(Two))} ${text(Empty)}"
}

main! = |_| {
	echo!("${letter(A("x"))} ${letter(A("y"))} ${letter(B("b"))} ${letter(C)} ${letter(D(3, 4))}\n")
	echo!("${held(Hold(A("h")))} ${held(Hold(C))} ${held(Hold(D(1, 2)))} ${held(Not)}\n")
	echo!("${nested(In(A))} ${nested(In(B))} ${nested(In(C))} ${nested(A)} ${nested(B)} ${nested(C)}\n")
	r = with_field("hi", 7)
	echo!("${fields({ a: "r", b: 1, c: 2 })} ${first(r)} ${r.b.to_str()} ${r.c.to_str()} ${Str.inspect(r)}\n")
	echo!("${open_letter(letters(A("x")), "other")} ${open_letter(letters(B(5)), "other")} ${open_letter(letters(C), "other")} ${open_letter(letters(D(1)), "other")} ${open_fields(more_fields)}\n")
	echo!("${local(7.U64, |n| n.to_str())} ${local("s", |s| s)}\n")
	Ok({})
}
