app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

## The list supplies both the elements to read and the initial accumulator.
## Each append must leave the remaining input elements unchanged.
double_items : List(U64) -> List(U64)
double_items = |items| items.fold(items, |state, item| state.append(item))

## The source window and the range within it each contribute an offset.
append_offset : List(U64) -> List(U64)
append_offset = |items| {
	width = items.len() // 2
	window = items.sublist({ start: 1, len: width })
	items.append_sublist(window, { start: 1, len: width })
}

## The range lies strictly inside the source window, so the clamp to the
## window's end never shortens it and its length is observable.
append_interior : List(U64) -> List(U64)
append_interior = |items| {
	width = items.len() // 2
	window = items.sublist({ start: 1, len: width })
	items.append_sublist(window, { start: 1, len: width // 2 })
}

## The source spans both sides of the destination window on larger inputs.
append_sibling : List(U64) -> List(U64)
append_sibling = |items| {
	left = items.sublist({ start: 2, len: items.len() // 2 })
	right = items.sublist({ start: 1, len: items.len() })
	left.append_sublist(right, { start: 0, len: items.len() })
}

## Build the expected contents one element at a time, independently of slicing.
copy_range : List(U64), U64, U64 -> List(U64)
copy_range = |items, start, end| {
	var $out = []
	var $index = start
	while $index < end and $index < items.len() {
		$out = $out.append(items.get($index) ?? crash "missing list element")
		$index = $index + 1
	}
	$out
}

## A shared append may request one buffer. A fold may grow repeatedly,
## but geometric growth keeps cumulative traffic linear in the length.
append_budget : U64, Star.Stats -> Bool
append_budget = |n, stats| stats.allocs + stats.reallocs <= 1 and stats.requested_bytes <= 128 + 32 * n

valid : List(U64), List(U64), List(U64), List(U64) -> [ChangedAlias, WrongResult, Correct]
valid = |input, snapshot, actual, expected|
	if input != snapshot {
		ChangedAlias
	} else if actual != expected {
		WrongResult
	} else {
		Correct
	}

ref_str : U64 -> Str
ref_str = |v| "list-alias-heap-${v.to_str()}-padded-past-24"

consume_and_read : List(Str), List(Str) -> List(Str)
consume_and_read = |owned, borrowed| {
	var $acc = owned.clear()
	var $i = 0
	while $i < borrowed.len() {
		$acc = $acc.append(borrowed.get($i) ?? crash "borrowed index")
		$i = $i + 1
	}
	$acc
}

check_extra_shapes! : List(U64) => {}
check_extra_shapes! = |snapshot| {
	n = snapshot.len()
	width = n // 2
	expected = snapshot.concat(copy_range(snapshot, 2, 1 + width))

	# Unique & spare-capacity shapes.
	unique_dst = snapshot.map(|x| x)
	unique_src = snapshot.sublist({ start: 1, len: width })
	if unique_dst.append_sublist(unique_src, { start: 1, len: width }) != expected {
		crash "unique append_sublist failed"
	}
	spare_dst = snapshot.map(|x| x).reserve(width + 16)
	spare_got = OraclePolicy.branch_lss!(
		|{}| Star.expect_allocs_at_most!(0, || spare_dst.append_sublist(snapshot.sublist({ start: 1, len: width }), { start: 1, len: width })),
		|{}| spare_dst.append_sublist(snapshot.sublist({ start: 1, len: width }), { start: 1, len: width }),
	)
	if spare_got != expected {
		crash "spare append_sublist failed"
	}
	# Unique slice (parent dropped before append_sublist).
	unique_slice = snapshot.map(|x| x).prepend(999).append(888).sublist({ start: 1, len: n })
	if unique_slice.append_sublist(snapshot.sublist({ start: 1, len: width }), { start: 1, len: width }) != expected {
		crash "unique slice append_sublist failed"
	}

	# Multi-element refcounted List(Str).
	str_items = snapshot.map(ref_str)
	str_snap = str_items.map(|s| s)
	str_win = str_items.sublist({ start: 1, len: width })
	str_res = str_items.append_sublist(str_win, { start: 1, len: width })
	str_exp = expected.map(ref_str)
	if str_res != str_exp or str_items != str_snap {
		crash "refcounted List(Str) append_sublist failed or mutated alias"
	}

	# ZST List({}).
	zst = List.repeat({}, n)
	zst_win = zst.sublist({ start: 1, len: width })
	if zst.append_sublist(zst_win, { start: 1, len: width }).len() != expected.len() {
		crash "ZST append_sublist failed"
	}
	Star.mark!("shapes and zst")

	# #13447: dying-unique self-slice + non-inlined f(owned, borrowed) aliasing call.
	dying_dst = snapshot.map(ref_str)
	dying_res = dying_dst.append_sublist(dying_dst.sublist({ start: 1, len: width }), { start: 1, len: width })
	if dying_res != str_exp {
		crash "dying-unique self-slice append_sublist failed"
	}
	owned_slice_arg = snapshot.map(ref_str)
	if consume_and_read(owned_slice_arg, owned_slice_arg.sublist({ start: 1, len: width })) != copy_range(snapshot, 1, 1 + width).map(ref_str) {
		crash "non-inlined f(owned, borrowed slice) failed"
	}
	owned_same_arg = snapshot.map(ref_str)
	if consume_and_read(owned_same_arg, owned_same_arg) != snapshot.map(ref_str) {
		crash "non-inlined f(owned, borrowed same) failed"
	}

	# #13882: overlapping-buffer append_sublist (slice dst + wider src from same backing, and whole dst growing from non-zero-offset src slice).
	if n >= 3 {
		backing = snapshot.map(ref_str)
		dst_slice = backing.sublist({ start: 1, len: width })
		src_wider = backing.sublist({ start: 0, len: n })
		overlap_slice = dst_slice.append_sublist(src_wider, { start: 0, len: n })
		overlap_exp = copy_range(snapshot, 1, 1 + width).concat(snapshot).map(ref_str)
		if overlap_slice != overlap_exp {
			crash "overlapping slice append_sublist copied wrong range"
		}
		whole_grow = snapshot.map(ref_str)
		sub_grow = whole_grow.sublist({ start: 1, len: n - 1 })
		grown_res = whole_grow.append_sublist(sub_grow, { start: 0, len: n - 1 })
		grown_exp = snapshot.concat(copy_range(snapshot, 1, n)).map(ref_str)
		if grown_res != grown_exp {
			crash "whole dst growth from non-zero-offset same-backing slice failed"
		}
		Star.mark!("dying self-slice and overlap")
	}
}

test! : List(U64) => Fuzz.Outcome
test! = |items| {
	if items.len() > 512 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| run_test!(items))
	Fuzz.keep
}

run_test! : List(U64) => {}
run_test! = |items| {
	snapshot = copy_range(items, 0, items.len())
	n = snapshot.len()
	width = n // 2
	if n == 0 {
		Star.mark!("empty")
	}
	if n == 2 {
		Star.mark!("clamped")
	}
	if n >= 8 {
		Star.mark!("overlapping windows")
	}

	combined = Star.measure!("offset", || append_offset(items))
	expected = snapshot.concat(copy_range(snapshot, 2, 1 + width))
	if valid(items, snapshot, combined.value, expected) != Correct or OraclePolicy.lss_violated(!append_budget(n, combined.stats)) {
		crash "offset append changed a value or exceeded one linear buffer"
	}
	interior = Star.measure!("interior", || append_interior(items))
	interior_expected = snapshot.concat(copy_range(snapshot, 2, 2 + width // 2))
	if valid(items, snapshot, interior.value, interior_expected) != Correct or OraclePolicy.lss_violated(!append_budget(n, interior.stats)) {
		crash "interior append changed a value or exceeded one linear buffer"
	}
	siblings = Star.measure!("siblings", || append_sibling(items))
	sibling_expected = copy_range(snapshot, 2, 2 + width).concat(copy_range(snapshot, 1, n))
	if valid(items, snapshot, siblings.value, sibling_expected) != Correct or OraclePolicy.lss_violated(!append_budget(n, siblings.stats)) {
		crash "sibling append changed a value or exceeded one linear buffer"
	}
	folded = Star.measure!("fold", || double_items(items))
	if valid(items, snapshot, folded.value, snapshot.concat(snapshot)) != Correct {
		crash "fold changed the input or failed to double it"
	}
	if OraclePolicy.lss_violated(folded.stats.requested_bytes > 512 + 128 * n) {
		crash "fold copied the input repeatedly"
	}
	check_extra_shapes!(snapshot)

	if width >= 2 and snapshot.get(1) != snapshot.get(2) {
		wrong = snapshot.concat(copy_range(snapshot, 1, width))
		if valid(items, snapshot, wrong, expected) != WrongResult {
			crash "ignored window offset survived"
		}
		Star.mark!("mutant:offset")
		if valid(items.drop_last(1), snapshot, combined.value, expected) != ChangedAlias {
			crash "changed alias survived"
		}
		Star.mark!("mutant:alias")
		if valid(items, snapshot, interior.value.drop_last(1), interior_expected) != WrongResult {
			crash "shortened interior range survived"
		}
		Star.mark!("mutant:short range")
	}
}

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, index| index)

aliases = Fuzz.target_with!({
	name: "listAliasing",
	generator: Fuzz.list(Fuzz.u64, 512),
	test!,
	show: Str.inspect,
	examples: [0.U64, 1, 2, 3, 4, 5, 8, 31, 32, 63, 128, 257, 512].map(|n|
		Fuzz.example({ name: "length-${n.to_str()}", revision: "1", make: || sample(n) })),
}).with_goals(["empty", "clamped", "overlapping windows", "offset", "interior", "siblings", "fold", "shapes and zst", "dying self-slice and overlap", "mutant:offset", "mutant:alias", "mutant:short range"])

sizes : List(U64)
sizes = [256, 512, 1024, 2048, 4096, 8192]

target = Star.suite([
	aliases,
	Bench.workload({ name: "offset append", cases: sizes, setup: sample, run: append_offset, max_growth: Linear }),
	Bench.workload({ name: "interior append", cases: sizes, setup: sample, run: append_interior, max_growth: Linear }),
	Bench.workload({ name: "sibling append", cases: sizes, setup: sample, run: append_sibling, max_growth: Linear }),
	Bench.workload({ name: "mixed fold", cases: sizes, setup: sample, run: double_items, max_growth: Linear }),
])
