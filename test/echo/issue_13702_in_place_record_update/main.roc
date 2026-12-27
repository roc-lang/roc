# repro for https://github.com/roc-lang/roc/issues/13702
#
# Each step sets one byte of a record's list, then passes the old record to a
# helper that reads only its `tick`. The update runs in place in every
# build, whether the helper is in this module or another. Copying the 32 MiB
# list on each of those 200,000 steps would take many minutes.
#
# The last two loops update a list that a function has just handed back
# unchanged: `List.prefetched` here, and a check in another module.
import Ticks

State : { bytes : List(U8), tick : U32 }

advance_here = |state, n| {
	x = state.tick.plus_wrap(n)
	match x.bitwise_and(3) {
		0 => x.plus_wrap(1).bitwise_xor(x.shr_wrap(1))
		1 => x.plus_wrap(2).bitwise_xor(x.shr_wrap(2))
		2 => x.plus_wrap(3).bitwise_xor(x.shr_wrap(3))
		_ => x.plus_wrap(4).bitwise_xor(x.shr_wrap(4))
	}
}

run_here : State, U32 -> Try(State, [OutOfBounds])
run_here = |state, n| {
	if n == 0 return Ok(state)
	bytes = state.bytes.set(n.to_u64(), n.to_u8_wrap())?
	tick = advance_here(state, n)
	run_here({ bytes, tick }, n - 1)
}

run_imported : State, U32 -> Try(State, [OutOfBounds])
run_imported = |state, n| {
	if n == 0 return Ok(state)
	bytes = state.bytes.set(n.to_u64(), n.to_u8_wrap())?
	tick = Ticks.advance(state, n)
	run_imported({ bytes, tick }, n - 1)
}

run_prefetched : List(U8), U32 -> Try(List(U8), [OutOfBounds])
run_prefetched = |bytes, n| {
	if n == 0 return Ok(bytes)
	index = n.to_u64()
	run_prefetched(bytes.prefetched(index + 64).set(index, n.to_u8_wrap())?, n - 1)
}

run_checked : List(U8), U32 -> Try(List(U8), [OutOfBounds])
run_checked = |bytes, n| {
	if n == 0 return Ok(bytes)
	run_checked(Ticks.checked(bytes, n).set(n.to_u64(), n.to_u8_wrap())?, n - 1)
}

main! = |args| {
	zero = args.len().to_u8_wrap() * 0
	here = run_here({ bytes: List.repeat(zero, 33554432), tick: 1 }, 100000)?
	imported = run_imported(here, 100000)?
	prefetched = run_prefetched(imported.bytes, 100000)?
	checked = run_checked(prefetched, 100000)?
	echo!("${checked.get(77)?.to_str()} ${if here.tick == 0 "zero" else "nonzero"}")
	Ok({})
}
