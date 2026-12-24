import pf.Star
import ListHoProbe

## Two-operand calls for the listHo targets: both operands get a storage
## shape, the second rotated one step from the first, and both retained
## aliases must survive unchanged.
ListHoPair :: {}.{
	Case(a, r) : {
		label : Str,
		keys : List(U8),
		other : List(U8),
		shape : ListHoProbe.Shape,
		make : U8, U64 -> a,
		pad : a,
		heap : a -> U64,
		op : List(a), List(a) -> r,
		expected : r,
		storage : r -> U64,
		owned : U64,
		slack : U64,
		limit : U64,
	}

	## Afterwards the live set must hold both retained aliases, the result's
	## own storage and `owned` elements, plus at most `slack` input items a
	## view may still keep alive.
	run! : Case(a, r) => Star.Stats where [a.is_eq : a, a -> Bool, r.is_eq : r, r -> Bool]
	run! = |case| {
		second = ListHoProbe.rotate(case.shape, 1)
		expected_first = ListHoProbe.snapshot(case.keys, case.make, case.pad, case.shape)
		expected_second = ListHoProbe.snapshot(case.other, case.make, case.pad, second)
		base = Star.live_alloc_count!()
		# Separate locals, not a record: a field of a live record would keep
		# a borrowed input alive past the call.
		x_storage = ListHoProbe.owner(case.keys, case.make, case.pad, case.shape)
		x_keep = ListHoProbe.alias(x_storage, case.shape)
		x_input = ListHoProbe.view(x_storage, case.shape)
		y_storage = ListHoProbe.owner(case.other, case.make, case.pad, second)
		y_keep = ListHoProbe.alias(y_storage, second)
		y_input = ListHoProbe.view(y_storage, second)
		result = Star.measure!(case.label, || (case.op)(x_input, y_input))
		# Read before any check: the result and both aliases are used below,
		# so they are still alive here, and no message has been built yet.
		now = Star.live_alloc_count!()
		what = || "${case.label} on a ${ListHoProbe.name(case.shape)} list of ${case.keys.len().to_str()} and a ${ListHoProbe.name(second)} list of ${case.other.len().to_str()}"
		if result.value != case.expected {
			crash "${what()}: wrong result"
		}
		least = ListHoProbe.kept(x_keep, case.heap) + ListHoProbe.kept(y_keep, case.heap) + (case.storage)(result.value) + case.owned
		if now < base + least or now > base + least + case.slack {
			crash "${what()}: ${now.to_i64_wrap().minus_wrap(base.to_i64_wrap()).to_str()} allocations alive, expected ${least.to_str()} to ${(least + case.slack).to_str()}"
		}
		if x_keep != expected_first or y_keep != expected_second {
			crash "${what()}: a retained alias changed"
		}
		ListHoProbe.calls!(what(), case.limit, result.stats)
		result.stats
	}
}
