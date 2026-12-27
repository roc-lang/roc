app [main!] { pf: platform "../platform/main.roc" }

import pf.Stdout
import Inner
import Foo
import Applier
import Outer
import Outer2

# The app's own constants, which its compile-time evaluation reads by
# running `Inner`'s, `Applier`'s and `Foo`'s objects.
app_scaled : U64 -> U64
app_scaled = Inner.scaled

app_boxed : { f : U64 -> U64, label : Str }
app_boxed = Inner.boxed

app_tagged : [Apply(U64 -> U64), Skip]
app_tagged = Inner.tagged

app_applied : U64 -> U64
app_applied = Applier.make_applier(Foo.F)

apply_tag : [Apply(U64 -> U64), Skip], U64 -> U64
apply_tag = |tag, x|
	match tag {
		Apply(f) => f(x)
		Skip => 0
	}

main! = || {
	r = Outer.spec(3)
	Stdout.line!("spec: ${r.value.kind.to_str()} ${r.value.raw.to_str()} ${r.state.to_str()}")
	Stdout.line!("scaled: ${Outer.scaled(3).to_str()}")
	Stdout.line!("via_function: ${Outer.via_function(3).to_str()}")
	Stdout.line!("add_one: ${Outer.add_one(3).to_str()}")
	Stdout.line!("adder: ${(Outer.adder(2))(3).to_str()}")
	r2 = Outer2.spec(10)
	Stdout.line!("chained spec: ${r2.value.kind.to_str()} ${r2.value.raw.to_str()} ${r2.state.to_str()}")
	Stdout.line!("chained scaled: ${Outer2.scaled(5).to_str()}")
	boxed = Outer.boxed
	boxed_f = boxed.f
	Stdout.line!("boxed: ${boxed.label} ${boxed_f(3).to_str()}")
	Stdout.line!("boxed_f: ${Outer.boxed_f(4).to_str()}")
	Stdout.line!("tagged: ${apply_tag(Outer.tagged, 3).to_str()}")
	Stdout.line!("applied: ${Outer.applied(3).to_str()}")
	Stdout.line!("app scaled: ${app_scaled(5).to_str()}")
	app_f = app_boxed.f
	Stdout.line!("app boxed: ${app_boxed.label} ${app_f(5).to_str()}")
	Stdout.line!("app tagged: ${apply_tag(app_tagged, 5).to_str()}")
	Stdout.line!("app applied: ${app_applied(5).to_str()}")
}
