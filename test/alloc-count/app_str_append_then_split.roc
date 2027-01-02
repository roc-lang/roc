app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A string appended to in a loop and split after the loop is appended in
# place. The parts hold the string's allocation from where they are taken, so
# every append before them finds the string unique and writes into the
# capacity reserved before the loop: building the string allocates once, for
# that capacity, and the loop not at all. Splitting allocates nothing. Using
# the string again while the parts live then copies it, once.
build : Str, U64 -> Str
build = |piece, rounds| {
	var $out = Str.with_capacity(rounds * 32)
	var $index = 0
	while $index < rounds {
		$out = $out.concat(piece).concat(", ")
		$index = $index + 1
	}
	$out
}

run! : Str => Str
run! = |input| {
	rounds = Str.count_utf8_bytes(input) * 4

	build_before = Host.alloc_count!()
	built = build(input, rounds)
	build_allocs = Host.alloc_count!() - build_before

	split_before = Host.alloc_count!()
	parts = built.split_first(",")
	split_allocs = Host.alloc_count!() - split_before

	upper_before = Host.alloc_count!()
	upper = built.with_ascii_uppercased()
	upper_allocs = Host.alloc_count!() - upper_before

	before = match parts {
		Ok(found) => found.before
		Err(NotFound) => ""
	}

	"bytes: ${Str.count_utf8_bytes(upper).to_str()}, before: ${before}, allocations: ${build_allocs.to_str()} ${split_allocs.to_str()} ${upper_allocs.to_str()}"
}
