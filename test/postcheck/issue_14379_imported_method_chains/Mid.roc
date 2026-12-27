import Lib

Mid :: {}.{
	Thing := { n : U8 }.{
		label = |t| "thing ${t.n.to_str()}"
		to_inspect = Lib.render
		is_eq = Lib.same
	}

	make : U8 -> Thing
	make = |n| Thing.({ n: n })
}
