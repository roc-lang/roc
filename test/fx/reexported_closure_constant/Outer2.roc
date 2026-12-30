import Outer

# A second re-export, of values `Outer` stored.
Outer2 :: {}.{
	spec : U64 -> { value : { kind : U8, raw : U64 }, state : U64 }
	spec = Outer.spec

	scaled : U64 -> U64
	scaled = Outer.scaled
}
