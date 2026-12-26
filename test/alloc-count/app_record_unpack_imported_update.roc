app [run!] { pf: platform "./platform/main.roc" }

import pf.Host
import UnpackOuter

# `UnpackOuter.write_direct` unpacks its uniquely owned record with `match`
# and replaces one field with the result of `UnpackInner.insert`, a method of
# another module that overwrites a present key. The field's `Dict` stays
# unique through both calls, so every update is in place: the updates
# allocate fewer times than there are updates, where copying the table would
# allocate at least once per update.
run! : Str => Str
run! = |input| {
	count = 8000 + Str.count_utf8_bytes(input)
	base = (0.U64).until(count).fold(UnpackOuter.empty({}), |o, k| o.insert(k, k))

	before = Host.alloc_count!()
	out = (0.U64).until(2000).fold(base, |o, i| o.write_direct(i % count, i + 1))
	update_allocs = Host.alloc_count!() - before

	expect out.len() == count

	verdict = if update_allocs < 2000 "fewer than" else "at least as many as"
	"2000 updates of ${count.to_str()} rows: allocations ${verdict} the updates"
}
