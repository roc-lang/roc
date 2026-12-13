app [main!] { pf: platform "../platform/main.roc" }

import pf.Stdout
import Outer
import Outer2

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
}
