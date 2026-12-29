app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Repro for issue 14487. `list.set(index, value).ok_or(list)` on a uniquely owned list must update it
# in place wherever it is written. The helper reads its fallback on only some
# paths, so a helper left as a call would keep the old list alive across the
# write and copy the whole list every time. Each helper is used at two or more
# places, since a helper with a single use is inlined anyway.

# A recursive closure with a capture.
mark : List(U8), U64, U8 -> List(U8)
mark = |list, step, mask| {
	limit = list.len()
	loop = |current, index| {
		if index >= limit {
			current
		} else {
			byte = current.get(index).ok_or(0)
			loop(current.set(index, byte.bitwise_or(mask)).ok_or(current), index + step)
		}
	}
	loop(list, 0)
}

# A recursive function without one.
fill : List(U8), U64 -> List(U8)
fill = |list, index| {
	if index >= list.len() {
		list
	} else {
		fill(list.set(index, 1).ok_or(list), index + 1)
	}
}

Change : [Changed(List(U8)), Unchanged]

keep : Change, List(U8) -> List(U8)
keep = |change, old| {
	match change {
		Changed(new) => new
		Unchanged => old
	}
}

# The fallback is read on only some paths of a function this one calls.
keep_nested : Change, List(U8), U64 -> List(U8)
keep_nested = |change, old, extra| {
	kept = keep(change, old)
	if (extra > 1000) kept.append(0) else kept
}

# A loop in the helper does not decide whether its caller copies a list.
keep_after_loop : Change, List(U8), U64 -> List(U8)
keep_after_loop = |change, old, count| {
	var $total = 0
	var $index = 0
	while $index < count {
		$total = $total + $index % 3
		$index = $index + 1
	}
	match change {
		Changed(new) => if ($total > 1000) [] else new
		Unchanged => old
	}
}

# The fallback arrives in the same record as the new list.
keep_field : { change : Change, old : List(U8) } -> List(U8)
keep_field = |state| {
	match state.change {
		Changed(new) => new
		Unchanged => state.old
	}
}

known : List(U8), U64 -> List(U8)
known = |list, index| {
	if index >= list.len() {
		list
	} else {
		first = keep(Changed(list.set(index, 1) ?? []), list)
		second = keep(Changed(first.set(index, 2) ?? []), first)
		known(second, index + 1)
	}
}

nested : List(U8), U64 -> List(U8)
nested = |list, index| {
	if index >= list.len() {
		list
	} else {
		first = keep_nested(Changed(list.set(index, 1) ?? []), list, index)
		second = keep_nested(Changed(first.set(index, 2) ?? []), first, index)
		nested(second, index + 1)
	}
}

in_record : List(U8), U64 -> List(U8)
in_record = |list, index| {
	if index >= list.len() {
		list
	} else {
		first = keep_field({ change: Changed(list.set(index, 1) ?? []), old: list })
		second = keep_field({ change: Changed(first.set(index, 2) ?? []), old: first })
		in_record(second, index + 1)
	}
}

after_loop : List(U8), U64 -> List(U8)
after_loop = |list, index| {
	if index >= list.len() {
		list
	} else {
		first = keep_after_loop(Changed(list.set(index, 1) ?? []), list, index % 4)
		second = keep_after_loop(Changed(first.set(index, 2) ?? []), first, index % 4)
		after_loop(second, index + 1)
	}
}

sum : List(U8) -> U64
sum = |list| list.fold(0, |total, byte| total + byte.to_u64())

measure! : Str, List(U8), (List(U8) -> List(U8)) => Str
measure! = |name, list, update| {
	before = Host.alloc_count!()
	updated = update(list)
	allocs = Host.alloc_count!() - before
	"${name} ${sum(updated).to_str()}/${allocs.to_str()}"
}

run! : Str => Str
run! = |input| {
	size = Str.count_utf8_bytes(input) * 4
	fresh = || List.repeat(0, size)

	results = [
		measure!("closure", fresh(), |list| mark(mark(list, 3, 1), 5, 2)),
		measure!("function", fresh(), |list| fill(list, 0)),
		measure!("known", fresh(), |list| known(list, 0)),
		measure!("nested", fresh(), |list| nested(list, 0)),
		measure!("in_record", fresh(), |list| in_record(list, 0)),
		measure!("after_loop", fresh(), |list| after_loop(list, 0)),
	]

	# A list still read after the write must be copied, not changed.
	shared = fresh()
	changed = known(shared, 0)
	expect sum(shared) == 0
	expect sum(changed) == size * 2

	"${size.to_str()} bytes, sum/allocations: ${Str.join_with(results, ", ")}"
}
