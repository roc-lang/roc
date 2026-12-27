app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

main! = || {
	Stdout.line!("done")
}

double = |n| n * 2

expect! {
	Stdout.line!("first")
	double(1) == 2
}

expect double(2) == 4

expect! {
	Stdout.line!("second")
	double(3) == 6
}
