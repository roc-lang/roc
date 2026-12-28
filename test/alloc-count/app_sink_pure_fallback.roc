app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A PureTotal fallback computation evaluated eagerly before a match whose
# result is consumed only in one arm is sunk into that arm before ARC in
# optimized builds (`--opt=speed`, `--opt=size`), confining both its
# allocations and its RC traffic to the cold arm.
make_fallback : Str, U64 -> Str
make_fallback = |base, i| Str.concat(Str.concat(base, "-fallback-"), i.to_str())

run! : Str => Str
run! = |input| {
	base = Str.concat("a-long-heap-allocated-string-for-testing-", input)
	iters = 10000 + Str.count_utf8_bytes(input)
	before = Host.alloc_count!()
	var $acc = 0.U64
	var $i = 0.U64
	while $i < iters {
		res : Try(Str, [Empty])
		res = if (($i.bitwise_and(4095)) == 4095) Err(Empty) else Ok(base)
		fallback = make_fallback(base, $i)
		chosen = match res {
			Ok(v) => v
			Err(Empty) => fallback
		}
		$acc = $acc.plus_wrap(chosen.count_utf8_bytes())
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before
	expect $acc == 570940
	"iters=${iters.to_str()} acc=${$acc.to_str()} allocs=${allocs.to_str()}"
}
