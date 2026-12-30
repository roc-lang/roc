# Methods that name functions whose bodies hold number literals, for a module
# that calls them (`MethodAliasLiterals.roc`).
MethodAliasLiteralsDep := [].{
	Num := [N(U64)].{
		# Generic in the literal's type: the alias's own scheme takes the literal.
		add : Num, w -> w where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
		add = add_with
		add_with : Num, w -> w where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
		add_with = |_, w| w + 100

		# Closed at the alias: its literals are this module's.
		closed : Num, U64 -> U64
		closed = add_with

		# Through two aliases.
		twice : Num, w -> w where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
		twice = add
	}

	num : U64 -> Num
	num = |n| Num.N(n)

	# A type declared in a generic function, whose value leaves it.
	local : a -> (U8 -> (Str, U64)) where [a.status : a -> Str]
	local = |x| {
		Inner := [In(a)].{
			show : Inner, w -> (Str, w) where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
			show = show_with
			show_with : Inner, w -> (Str, w) where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
			show_with = |In(v), w| (v.status(), w + 7)
		}
		i = Inner.In(x)
		|_| i.show(1.U64)
	}

	Odd := [O(U64)].{
		from_numeral : Numeral -> Try(Odd, [InvalidNumeral(Str)])
		from_numeral = |_| Ok(O(41))
		plus : Odd, Odd -> Odd
		plus = |O(a), O(b)| O(a + b)
		value : Odd -> U64
		value = |O(a)| a
	}

	# The alias closes the literal's type at a type of this module.
	local_closed : a -> (U8 -> (Str, U64)) where [a.status : a -> Str]
	local_closed = |x| {
		Inner := [In(a)].{
			show : Inner, Odd -> (Str, Odd)
			show = show_with
			show_with : Inner, w -> (Str, w) where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
			show_with = |In(v), w| (v.status(), w + 7)
		}
		i = Inner.In(x)
		|_| {
			(s, n) = i.show(Odd.O(1))
			(s, n.value())
		}
	}

	Top := [T].{
		show : Top, Odd -> Odd
		show = show_with
		show_with : Top, w -> w where [w.plus : w, w -> w, w.from_numeral : Numeral -> Try(w, [InvalidNumeral(Str)])]
		show_with = |_, w| w + 7
	}
}
