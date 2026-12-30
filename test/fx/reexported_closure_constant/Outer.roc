import Inner
import Foo
import Applier

# Constants whose values compile-time evaluation reads from `Inner`'s
# constants by running `Inner`'s object.
Outer :: {}.{
	spec : Inner.Gen({ kind : U8, raw : U64 })
	spec = Inner.piece

	scaled : U64 -> U64
	scaled = Inner.scaled

	via_function : U64 -> U64
	via_function = Inner.get_scaled({})

	add_one : U64 -> U64
	add_one = Inner.adder(1)

	adder : U64 -> (U64 -> U64)
	adder = Inner.adder

	boxed : { f : U64 -> U64, label : Str }
	boxed = Inner.boxed

	boxed_f : U64 -> U64
	boxed_f = Inner.boxed.f

	tagged : [Apply(U64 -> U64), Skip]
	tagged = Inner.tagged

	# A function value of `Applier` capturing the dictionary entry of
	# `Foo.m`, a lambda written in that callable binding's body.
	applied : U64 -> U64
	applied = Applier.make_applier(Foo.F)
}
