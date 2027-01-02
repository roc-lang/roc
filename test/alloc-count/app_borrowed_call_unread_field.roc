app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A step function appends to one list field of a state record and then passes
# the record to a borrowing helper that never reads that list. The helper takes
# the new list's length, so it has to run after the append. The append must
# still update the list in place: each case reports the allocations made by
# all steps, which must be 0 because the list is created with enough capacity.
VmState : { stack : List(U64), pc : U64, env : List(U64) }

# Recursive, so no optimization level inlines these. Both borrow the state and
# never read `stack`.
calc_pc_scalar : VmState, U64, U64 -> U64
calc_pc_scalar = |state, len, k| if k == 0 state.pc + len else calc_pc_scalar(state, len, k - 1)

calc_pc_sibling : VmState, U64, U64 -> U64
calc_pc_sibling = |state, len, k| if k == 0 state.pc + len + List.len(state.env) else calc_pc_sibling(state, len, k - 1)

step_scalar : VmState, U64 -> VmState
step_scalar = |state, x| {
	next_stack = state.stack.append(x)
	next_pc = calc_pc_scalar(state, next_stack.len(), 3)
	{ stack: next_stack, pc: next_pc, env: state.env }
}

step_sibling : VmState, U64 -> VmState
step_sibling = |state, x| {
	next_stack = state.stack.append(x)
	next_pc = calc_pc_sibling(state, next_stack.len(), 3)
	{ stack: next_stack, pc: next_pc, env: state.env }
}

# The stack's capacity depends on `n`, so it is allocated at run time rather
# than built as a constant, which the first append would have to copy.
initial : U64 -> VmState
initial = |n| { stack: List.with_capacity(256 + n), pc: n, env: List.with_capacity(4).append(n) }

scalar! : U64 => Str
scalar! = |n| {
	var $s = initial(n)
	var $i = 0
	before = Host.alloc_count!()
	while $i < 200 {
		$s = step_scalar($s, $i)
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before
	"scalar ${allocs.to_str()}/${List.len($s.stack).to_str()}"
}

sibling! : U64 => Str
sibling! = |n| {
	var $s = initial(n)
	var $i = 0
	before = Host.alloc_count!()
	while $i < 200 {
		$s = step_sibling($s, $i)
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before
	"sibling ${allocs.to_str()}/${List.len($s.stack).to_str()}/${List.len($s.env).to_str()}"
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	"${scalar!(n)}, ${sibling!(n)}"
}
