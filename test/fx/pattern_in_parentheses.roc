app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

(limit) = 9.U64

increment : U64 -> U64
increment = |(x)| x + 1

describe : [One(U64), Two] -> U64
describe = |item| match item {
	One((1 as x)) => x
	One((x)) => x * 2
	Two => 0
}

main! = || {
	(start) = 5
	Stdout.line!("parameter: ${increment(start).to_str()}")
	Stdout.line!("branch: ${describe(One(1)).to_str()} ${describe(One(7)).to_str()}")
	var $sum = 0.U64
	for (n) in [1, 2, 3] {
		$sum = $sum + n
	}
	Stdout.line!("loop: ${$sum.to_str()}")
	Stdout.line!("top level: ${limit.to_str()}")
}
