import pf.Fuzz
import pf.Star
import OraclePolicy

## Storage shapes, element families and allocation accounting shared by the
## listHo targets. Inputs are built here with `with_capacity`, `append`,
## `reserve` and `sublist` only, so no listHo target's reference depends on
## the higher-order builtin it checks.
ListHoProbe :: {}.{

	## How an input list owns its storage. `Unique` and `Spare` are uniquely
	## owned, non-slice lists; `Spare` also has unused capacity. `Shared`
	## keeps an alias alive across the operation. `Slice` is a seamless slice
	## at offset 1 whose owner was already dropped, and `SharedSlice` keeps
	## that owner alive.
	Shape : [Unique, Spare, Shared, Slice, SharedSlice]

	shapes : List(Shape)
	shapes = [Unique, Spare, Shared, Slice, SharedSlice]

	name : Shape -> Str
	name = |shape| match shape {
		Unique => "unique"
		Spare => "spare"
		Shared => "shared"
		Slice => "slice"
		SharedSlice => "shared slice"
	}

	## Whether an alias keeps the input's storage alive after the call.
	retains : Shape -> Bool
	retains = |shape| match shape {
		Shared => True
		SharedSlice => True
		_ => False
	}

	## Whether the input owns its whole allocation alone, so a builtin may
	## reuse it in place.
	owned : Shape -> Bool
	owned = |shape| match shape {
		Unique => True
		Spare => True
		_ => False
	}

	## Rotate through the shapes so that secondary operands vary too.
	rotate : Shape, U64 -> Shape
	rotate = |shape, by| {
		start = match shape {
			Unique => 0
			Spare => 1
			Shared => 2
			Slice => 3
			SharedSlice => 4
		}
		shapes.get((start + by) % 5) ?? crash "rotate: five shapes"
	}

	## Element families. Each element is made from a byte and its position.
	u64 : U8, U64 -> U64
	u64 = |k, _| k.to_u64()

	## Text whose byte length encodes the byte. Every fourth byte gives an
	## inline string; the rest give a separate heap allocation each.
	text_len : U8 -> U64
	text_len = |k| if k % 4 == 0 {
		(k % 20).to_u64()
	} else {
		24 + k.to_u64()
	}

	text : U8, U64 -> Str
	text = |k, _| Str.repeat("k", text_len(k))

	## A two-item list of text owns one buffer plus its heap strings.
	texts : U8, U64 -> List(Str)
	texts = |k, i| [text(k, i), text(k // 2 + 1, i)]

	key_text : Str -> U64
	key_text = |s| s.count_utf8_bytes()

	key_texts : List(Str) -> U64
	key_texts = |l| key_text(l.get(0) ?? "")

	heap_text : Str -> U64
	heap_text = |s| if s.count_utf8_bytes() >= 24 {
		1
	} else {
		0
	}

	heap_texts : List(Str) -> U64
	heap_texts = |l| (
		if l.capacity() > 0 {
			1
		} else {
			0
		}
	) + heap_sum(l, heap_text)

	heap_none : a -> U64
	heap_none = |_| 0

	## Zero-sized items: `List({})` has no buffer or element storage.
	zst : U8, U64 -> {}
	zst = |_, _| {}

	## Heap objects the items own, summed with an explicit loop.
	heap_sum : List(a), (a -> U64) -> U64
	heap_sum = |items, heap| {
		var $total = 0
		var $i = 0
		while $i < items.len() {
			$total = $total + heap(items.get($i) ?? crash "heap_sum index")
			$i = $i + 1
		}
		$total
	}

	## Fresh items, one new allocation per heap element.
	fresh : List(U8), (U8, U64 -> a) -> List(a)
	fresh = |keys, make| {
		var $out = List.with_capacity(keys.len())
		var $i = 0
		while $i < keys.len() {
			$out = $out.append(make(keys.get($i) ?? crash "fresh index", $i))
			$i = $i + 1
		}
		$out
	}

	## The items between two freshly constructed pads. For heap-allocated
	## element families (`Str`, `List(Str)`), the pads own heap storage so
	## dropping an unshared `Slice` must decref hidden prefix and suffix items.
	framed : List(U8), (U8, U64 -> a), a -> List(a)
	framed = |keys, make, _| {
		front = make(253, keys.len() + 1)
		back = make(255, keys.len() + 2)
		var $out = List.with_capacity(keys.len() + 2).append(front)
		var $i = 0
		while $i < keys.len() {
			$out = $out.append(make(keys.get($i) ?? crash "framed index", $i))
			$i = $i + 1
		}
		$out.append(back)
	}

	## The storage an input of `shape` lives in: the list itself, or the
	## framed list a slice views.
	owner : List(U8), (U8, U64 -> a), a, Shape -> List(a)
	owner = |keys, make, pad, shape| match shape {
		Unique => fresh(keys, make)
		Shared => fresh(keys, make)
		Spare => fresh(keys, make).reserve(keys.len() + 8)
		Slice => framed(keys, make, pad)
		SharedSlice => framed(keys, make, pad)
	}

	## The retained alias of `storage`: the storage itself for a shared
	## shape, otherwise an empty list.
	alias : List(a), Shape -> List(a)
	alias = |storage, shape| if (retains(shape)) storage else []

	## The input over `storage`: the storage itself, or a slice at offset one
	## that leaves out both pads.
	view : List(a), Shape -> List(a)
	view = |storage, shape| match shape {
		Slice => storage.sublist({ start: 1, len: storage.len() - 2 })
		SharedSlice => storage.sublist({ start: 1, len: storage.len() - 2 })
		_ => storage
	}

	## Build an input as three separate locals:
	##
	##     storage = ListHoProbe.owner(keys, make, pad, shape)
	##     keep = ListHoProbe.alias(storage, shape)
	##     input = ListHoProbe.view(storage, shape)
	##
	## A record holding both the input and the alias would keep the input's
	## buffer alive until the alias dies too: the compiler releases a field
	## taken out of a record only when the whole record is released. So a
	## live check right after a call that borrows its input needs separate
	## locals. Built and build are for checks that do not depend on that.
	Built(a) : { input : List(a), keep : List(a) }

	build : List(U8), (U8, U64 -> a), a, Shape -> Built(a)
	build = |keys, make, pad, shape| {
		storage = owner(keys, make, pad, shape)
		keep = alias(storage, shape)
		{ input: view(storage, shape), keep }
	}

	## What the retained alias must still hold, built independently.
	snapshot : List(U8), (U8, U64 -> a), a, Shape -> List(a)
	snapshot = |keys, make, pad, shape| match shape {
		Shared => fresh(keys, make)
		SharedSlice => framed(keys, make, pad)
		_ => []
	}

	## Allocations the retained alias owns: its buffer and its items.
	kept : List(a), (a -> U64) -> U64
	kept = |keep, heap| (
		if keep.capacity() > 0 {
			1
		} else {
			0
		}
	) + heap_sum(keep, heap)

	Balance : [Balanced, Leaked, OverReleased]

	balance : U64, U64 -> Balance
	balance = |expected, actual|
		if actual > expected {
			Leaked
		} else if actual < expected {
			OverReleased
		} else {
			Balanced
		}

	## Require between `least` and `least + slack` allocations alive beyond
	## `base`, given `now`, a live count read right after the statement under
	## test. The compiler releases a value right after its last use, so read
	## `now` before computing `least` from the values it counts, use those
	## values afterwards, and allocate nothing uncounted between `base` and
	## `now`: messages are thunks for that reason.
	within! : U64, U64, U64, U64, (() -> Str) => {}
	within! = |base, now, least, slack, describe| {
		if now < base + least or now > base + least + slack {
			alive = now.to_i64_wrap().minus_wrap(base.to_i64_wrap()).to_str()
			crash "${describe()}: ${alive} allocations alive, expected ${least.to_str()} to ${(least + slack).to_str()}"
		}
	}

	## Require exactly `expected` allocations alive beyond `base`; see within!.
	live! : U64, U64, U64, (() -> Str) => {}
	live! = |base, now, expected, describe| within!(base, now, expected, 0, describe)

	## Require at most `limit` allocation requests.
	calls! : Str, U64, Star.Stats => {}
	calls! = |what, limit, stats| {
		if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > limit) {
			crash "${what}: ${(stats.allocs + stats.reallocs).to_str()} allocation requests, at most ${limit.to_str()} allowed: ${Str.inspect(stats)}"
		}
	}

	Case(a, r) : {
		label : Str,
		keys : List(U8),
		shape : Shape,
		make : U8, U64 -> a,
		pad : a,
		heap : a -> U64,
		op : List(a) -> r,
		expected : r,
		storage : r -> U64,
		owned : U64,
		limit : U64,
	}

	## The buffer a list result owns, if it holds one.
	own : List(b) -> U64
	own = |list| if (list.capacity() > 0) 1 else 0

	## A result that owns no storage of its own, such as a number or the
	## retained alias itself.
	borrowed : r -> U64
	borrowed = |_| 0

	## Run one call on a freshly shaped input. Afterwards the live set must be
	## exactly the retained alias, the storage the result owns and `owned`,
	## the result's element allocations that nothing else keeps alive. So an
	## input item the call should release and did not, or released twice, is
	## caught right after the call. The alias must be unchanged.
	run! : Case(a, r) => Star.Stats where [a.is_eq : a, a -> Bool, r.is_eq : r, r -> Bool]
	run! = |case| run_within!(case, 0)

	## Like run!, but up to `slack` more input items may stay alive until the
	## result is dropped, as a view into the input's storage may keep them.
	run_within! : Case(a, r), U64 => Star.Stats where [a.is_eq : a, a -> Bool, r.is_eq : r, r -> Bool]
	run_within! = |case, slack| {
		expected_keep = snapshot(case.keys, case.make, case.pad, case.shape)
		base = Star.live_alloc_count!()
		storage = owner(case.keys, case.make, case.pad, case.shape)
		keep = alias(storage, case.shape)
		input = view(storage, case.shape)
		result = Star.measure!(case.label, || (case.op)(input))
		# Read before any check: the result and the alias are used below, so
		# both are still alive here.
		now = Star.live_alloc_count!()
		what = || "${case.label} on a ${name(case.shape)} list of ${case.keys.len().to_str()}"
		if result.value != case.expected {
			crash "${what()}: wrong result"
		}
		least = kept(keep, case.heap) + (case.storage)(result.value) + case.owned
		within!(base, now, least, slack, what)
		if keep != expected_keep {
			crash "${what()}: the retained alias changed"
		}
		calls!(what(), case.limit, result.stats)
		result.stats
	}

	## Nothing allocated after `base` may still be alive; see within!.
	settled! : U64, (() -> Str) => {}
	settled! = |base, describe| {
		now = Star.live_alloc_count!()
		within!(base, now, 0, OraclePolicy.when_boxy(1, 0), describe)
	}

	small : Fuzz.Generator(List(U8))
	small = Fuzz.list(Fuzz.u8, 40)

	## Lengths that straddle empty, singleton and the generated maximum.
	lengths : List(U64)
	lengths = [0, 1, 2, 3, 7, 8, 9, 31, 40]

	ramp : U64, U8 -> List(U8)
	ramp = |n, step| {
		var $out = List.with_capacity(n)
		var $i = 0
		while $i < n {
			$out = $out.append($i.to_u8_wrap().times_wrap(step).plus_wrap(1))
			$i = $i + 1
		}
		$out
	}

	sizes : List(U64)
	sizes = [256, 1024, 4096, 16384, 65536]
}
