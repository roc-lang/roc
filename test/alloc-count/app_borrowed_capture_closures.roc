app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# repro for https://github.com/roc-lang/roc/issues/12678
#
# `once` and `twice` only call their function parameter, so a closure built for
# one of these calls never escapes the procedure that built it. Each lambda
# below only reads the string or list it captures. Building the closure
# therefore needs no heap allocation, however many times the loop runs, under
# `--specialize=no` as under `--specialize=yes`.
once : (U64 -> U64), U64 -> U64
once = |f, x| f(x) + 1

twice : (U64 -> U64), U64 -> U64
twice = |f, x| f(x) + f(x + 1)

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	word = Str.concat("a string too long to be stored inline: ", input)
	list = List.repeat(word, 5)
	var $sum = 0

	str_before = Host.alloc_count!()
	var $i = 0
	while $i < 10 {
		$sum = $sum + once(|x| x + Str.count_utf8_bytes(word), $i)
		$sum = $sum + twice(|x| x + Str.count_utf8_bytes(word), $i)
		$i = $i + 1
	}
	str_allocs = Host.alloc_count!() - str_before

	list_before = Host.alloc_count!()
	var $j = 0
	while $j < 10 {
		$sum = $sum + once(|x| x + List.len(list), $j)
		$sum = $sum + twice(|x| x + List.len(list), $j)
		$j = $j + 1
	}
	list_allocs = Host.alloc_count!() - list_before

	"closures reading a capture: string ${str_allocs.to_str()} allocations, list ${list_allocs.to_str()} allocations, sum ${$sum.to_str()}"
}
