# Literals converted through methods that are other names for functions.
import MethodAliasLiteralsDep

MethodAliasLiterals := [].{}

# Constants whose evaluation reads `base` only through the function a method
# names, or through the conversion of a literal in it.
by_dispatch : U64
by_dispatch = Box2.B(2).get()

by_dispatch_lit : Odd
by_dispatch_lit = Box2.B(2).lit()

Box2 := [B(U64)].{
	get : Box2 -> U64
	get = get_with
	get_with : Box2 -> U64
	get_with = |B(n)| n + base
	lit : Box2 -> Odd
	lit = lit_with
	lit_with : Box2 -> n where [n.from_numeral : Numeral -> Try(n, [InvalidNumeral(Str)])]
	lit_with = |_| 77
}

Odd := [O(U64)].{
	from_numeral : Numeral -> Try(Odd, [InvalidNumeral(Str)])
	from_numeral = |_| Ok(O(base * 2))
	is_eq : Odd, Odd -> Bool
	is_eq = |O(a), O(b)| a == b
	num : Odd -> U64
	num = |O(a)| a
}

number : U64
number = by_dispatch_lit.num()

base : U64
base = List.len([1, 2, 3.U8].map(|x| x + 1)) * 2

# The conversion method is itself another name for a function.
Aliased := [A(U64)].{
	from_numeral : Numeral -> Try(Aliased, [InvalidNumeral(Str)])
	from_numeral = convert

	convert : Numeral -> Try(Aliased, [InvalidNumeral(Str)])
	convert = |_| Ok(A(41))

	value : Aliased -> U64
	value = |A(n)| n
}

aliased : Aliased
aliased = 12

in_block : U64
in_block = {
	Local := [L(U64)].{
		from_numeral : Numeral -> Try(Local, [InvalidNumeral(Str)])
		from_numeral = convert

		convert : Numeral -> Try(Local, [InvalidNumeral(Str)])
		convert = |_| Ok(L(43))

		value : Local -> U64
		value = |L(n)| n
	}
	local : Local
	local = 12
	local.value()
}

Wrap(w) := [W(w)].{
	tag : Wrap(w) -> Str where [w.plus : w, w -> w, w.to_str : w -> Str, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
	tag = |W(n)| (n + 3).to_str()
}

Inner := [In].{
	show : Inner, Wrap(b) -> Str where [b.plus : b, b -> b, b.to_str : b -> Str, b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]
	show = show_with
	show_with : Inner, f -> Str where [f.tag : f -> Str]
	show_with = |In, format| format.tag()
}

Job := [Pending].{
	status : Job -> Str
	status = |_| "status"
}

call_add : n, w -> w where [n.add : n, w -> w]
call_add = |n, w| n.add(w)

call_twice : n, U8 -> U8 where [n.twice : n, U8 -> U8]
call_twice = |n, w| n.twice(w)

generic : MethodAliasLiteralsDep.Num, w -> w where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
generic = |n, w| n.add(w) + n.twice(1)

constant : U32
constant = MethodAliasLiteralsDep.num(1).twice(5)

top : MethodAliasLiteralsDep.Odd
top = MethodAliasLiteralsDep.Top.T.show(MethodAliasLiteralsDep.Odd.O(3))

expect by_dispatch == 8
expect number == 12
expect aliased.value() == 41
expect in_block == 43
expect Str.concat(Inner.In.show(Wrap.W(4.U8)), Inner.In.show(Wrap.W(5.I64))) == "78"
expect MethodAliasLiteralsDep.num(1).add(5.U8) == 105
expect MethodAliasLiteralsDep.num(1).add(5.I64) == 105
expect MethodAliasLiteralsDep.num(1).closed(6) == 106
expect MethodAliasLiteralsDep.num(1).twice(7.U16) == 107
expect call_add(MethodAliasLiteralsDep.num(1), 8.U8) == 108
expect call_twice(MethodAliasLiteralsDep.num(1), 9) == 109
expect generic(MethodAliasLiteralsDep.num(1), 1.I32) == 202
expect constant == 105
expect MethodAliasLiteralsDep.local(Job.Pending)(0) == ("status", 8)
expect MethodAliasLiteralsDep.local_closed(Job.Pending)(0) == ("status", 42)
expect MethodAliasLiteralsDep.Top.T.show(MethodAliasLiteralsDep.Odd.O(2)).value() == 43
expect top.value() == 44
