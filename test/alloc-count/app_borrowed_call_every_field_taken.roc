app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A step function appends to the only list field of a state record and then
# passes the record to a borrowing helper that reads only its number. The take
# of the list leaves the record holding no refcounted field at the call, which
# reads only the record's inline bytes. The append must update the list in
# place: the case reports the allocations made by all steps, which must be 0
# because the list is created with enough capacity.
VmState : { stack : List(U64), pc : U64 }

# Recursive, so no optimization level inlines it.
calc_pc : VmState, U64, U64 -> U64
calc_pc = |state, len, k| if k == 0 state.pc + len else calc_pc(state, len, k - 1)

step : VmState, U64 -> VmState
step = |state, x| {
	next_stack = state.stack.append(x)
	next_pc = calc_pc(state, next_stack.len(), 3)
	{ stack: next_stack, pc: next_pc }
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	var $s = { stack: List.with_capacity(256 + n), pc: n }
	var $i = 0
	before = Host.alloc_count!()
	while $i < 200 {
		$s = step($s, $i)
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before
	"one ${allocs.to_str()}/${List.len($s.stack).to_str()}"
}
