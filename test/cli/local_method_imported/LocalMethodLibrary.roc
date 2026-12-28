LocalMethodLibrary := [].{
	show : a -> Str where [a.describe : a -> Str]
	show = |x| x.describe()

	Word := [Word(Str)].{
		name : Word -> Str
		name = |Word(x)| x
	}
	Number := [Number(U64)].{
		name : Number -> Str
		name = |Number(x)| x.to_str()
	}

	# `Wrapped` is declared in a generalized local function, and its method
	# reads that function's type variable.
	outer : Str -> Str
	outer = |s| {
		make : b -> Str where [b.name : b -> Str]
		make = |y| {
			Wrapped := [Wrap(b)].{
				describe : Wrapped -> Str
				describe = |Wrap(v)| v.name()
			}
			show(Wrapped.Wrap(y))
		}
		make(Word.Word(s)).concat(make(Number.Number(7)))
	}
}
