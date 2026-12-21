app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

## Checker for the public `U16x8.load_units` / `U32x4.load_units` loads, which
## read SIMD vectors out of a list of code units (roc-lang/roc#11700). The
## byte-based wide-UTF decoders load bytes instead, so this target stands on
## its own.
##
## Units come from a seamless slice of a larger parent at any unit offset, so
## loads are exercised misaligned for 16-byte vectors and right up against the
## slice's end, where a read past the slice would pick up parent units. Every
## index in `0..=len` plus one far index is checked: in-bounds loads must equal
## the slice's own units lane for lane, and the rest must be `OutOfBounds`,
## checked against scalar indexing into the source units. Loads borrow the
## list, so each measured load must not allocate, and nothing leaks. The
## result has a single error variant, so a wrong-variant mutant does not
## apply.
Case : { how : U8, before : U64, units : List(U64), after : U64, far : U64 }

generator : Fuzz.Generator(Case)
generator = {
	how: Fuzz.u8_in(0, 2),
	before: Fuzz.u64_in(0, 15),
	units: Fuzz.list(Fuzz.u64, 40),
	after: Fuzz.u64_in(0, 15),
	far: Fuzz.u64,
}.Fuzz

## Take `len` units at `start` of `parent` as a slice, three ways.
slice_of : List(a), U8, U64, U64 -> List(a)
slice_of = |parent, how, start, len| match how {
	0 => parent.sublist({ start, len })
	1 => parent.drop_first(start).drop_last(parent.len() - start - len)
	_ => parent.split_at(start).others.take_first(len)
}

# Contrasting padding lives outside the logical list. Use all 16 and
# 32 input bits, including the sign bit and maximum lane value.
pad16 : U64 -> List(U16)
pad16 = |n| List.repeat(0xFFFF, n)

pad32 : U64 -> List(U32)
pad32 = |n| List.repeat(0xFFFF_FFFF, n)

## Every index `0..=len`, then `far`.
indices : U64, U64 -> List(U64)
indices = |len, far| {
	var $out = List.with_capacity(len + 2)
	var $i = 0
	while $i <= len {
		$out = $out.append($i)
		$i = $i + 1
	}
	$out.append(far)
}

Verdict : [Correct, RejectedLoad, AcceptedPastEnd, WrongWidth, WrongLane]

# Scalar indexing into the original units, independent of slice construction.
# Compare index before subtracting, so even U64.highest is a valid test input.
check : List(a), U64, U64, Try(List(a), [OutOfBounds]) -> Verdict where [a.is_eq : a, a -> Bool]
check = |source, index, lanes, loaded| {
	valid = index <= source.len() and lanes <= source.len() - index
	match loaded {
		Err(OutOfBounds) => if (valid) RejectedLoad else Correct
		Ok(items) => {
			if !valid {
				return AcceptedPastEnd
			}
			if items.len() != lanes {
				return WrongWidth
			}
			for lane in (0.U64).until(lanes) {
				if items.get(lane) != source.get(index + lane) {
					return WrongLane
				}
			}
			Correct
		}
	}
}

verify! : List(a), List(a), U64, U64, U64, Try(List(a), [OutOfBounds]) => {} where [a.is_eq : a, a -> Bool]
verify! = |source, parent, start, index, lanes, loaded| {
	verdict = check(source, index, lanes, loaded)
	if verdict != Correct {
		crash "${lanes.to_str()} lanes at ${index.to_str()} of ${source.len().to_str()}: ${Str.inspect(verdict)}"
	}
	match loaded {
		Ok(items) => {
			if index + lanes == source.len() {
				Star.mark!(if (lanes == 8) "last U16x8" else "last U32x4")
				if check(source, index, lanes, Err(OutOfBounds)) != RejectedLoad {
					crash "accepted an exclusive end bound"
				}
				Star.mark!("mutant:reject-last")
			}
			if items.first() != items.last() and index == 0 {
				if check(source, index, lanes, Ok(items.rev())) != WrongLane {
					crash "accepted reversed lanes"
				}
				Star.mark!("mutant:reversed-lanes")
				if check(source, index, lanes, Ok(items.drop_last(1))) != WrongWidth {
					crash "accepted fewer than a full vector"
				}
				Star.mark!("mutant:short-load")
			}
			# A load that indexes the parent allocation instead of the slice.
			unshifted = parent.sublist({ start: index, len: lanes })
			if start > 0 and unshifted != source.sublist({ start: index, len: lanes }) {
				if check(source, index, lanes, Ok(unshifted)) != WrongLane {
					crash "accepted a load that ignored the slice offset"
				}
				Star.mark!("mutant:ignored-offset")
			}
		}
		Err(OutOfBounds) => {
			if index == U64.highest {
				Star.mark!("maximum index")
			}
			if source.len() >= lanes and index == source.len() - lanes + 1 {
				if check(source, index, lanes, Ok(source.take_last(lanes))) != AcceptedPastEnd {
					crash "accepted clamping an out-of-bounds load"
				}
				Star.mark!("mutant:clamp-to-end")
			}
		}
	}
}

# A load that materializes its lanes allocates a list; the zero ceiling used
# for every real load must reject it.
extra! : List(a) => {} where [a.is_eq : a, a -> Bool]
extra! = |units| {
	stats = Star.measure!("extra allocation control", || units.take_first(2).append(units.first() ?? crash "no unit")).stats
	if stats.allocs + stats.reallocs == 0 {
		crash "an allocating load went undetected"
	}
	Star.mark!("mutant:extra-allocation")
}

check16! : Case => {}
check16! = |case| {
	fresh = case.units.map(|n| n.to_u16_wrap())
	parent = pad16(case.before).concat(fresh).concat(pad16(case.after))
	snapshot = parent.fold(List.with_capacity(parent.len()), |out, unit| out.append(unit))
	units = slice_of(parent, case.how, case.before, fresh.len())
	if units != fresh {
		crash "U16 slice differs from input"
	}
	for index in indices(fresh.len(), case.far) {
		# Borrowing the list and returning a fixed-width vector needs no
		# heap bytes. Materialize the lanes only after the measurement.
		{ value: loaded, stats } = Star.measure!("U16x8.load_units", || U16x8.load_units(units, index))
		if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) {
			crash "U16x8.load_units allocated: ${Str.inspect(stats)}"
		}
		observed = match loaded {
			Ok(vector) => Ok(vector.to_list())
			Err(OutOfBounds) => Err(OutOfBounds)
		}
		verify!(fresh, snapshot, case.before, index, 8, observed)
	}
	Star.expect_no_leaks!(|| U16x8.load_units(units, 0))
	if !fresh.is_empty() {
		extra!(units)
	}
	if parent != snapshot or units != fresh {
		crash "U16x8.load_units changed its backing storage"
	}
}

check32! : Case => {}
check32! = |case| {
	fresh = case.units.map(|n| n.to_u32_wrap())
	parent = pad32(case.before).concat(fresh).concat(pad32(case.after))
	snapshot = parent.fold(List.with_capacity(parent.len()), |out, unit| out.append(unit))
	units = slice_of(parent, case.how, case.before, fresh.len())
	if units != fresh {
		crash "U32 slice differs from input"
	}
	for index in indices(fresh.len(), case.far) {
		{ value: loaded, stats } = Star.measure!("U32x4.load_units", || U32x4.load_units(units, index))
		if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) {
			crash "U32x4.load_units allocated: ${Str.inspect(stats)}"
		}
		observed = match loaded {
			Ok(vector) => Ok(vector.to_list())
			Err(OutOfBounds) => Err(OutOfBounds)
		}
		verify!(fresh, snapshot, case.before, index, 4, observed)
	}
	Star.expect_no_leaks!(|| U32x4.load_units(units, 0))
	if parent != snapshot or units != fresh {
		crash "U32x4.load_units changed its backing storage"
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.how > 2 or case.before > 15 or case.after > 15 or case.units.len() > 40 {
		return Fuzz.reject
	}
	check16!(case)
	check32!(case)
	if case.units.is_empty() {
		Star.mark!("empty")
	}
	if case.before > 0 and case.before % 8 == 0 and case.units.len() >= 8 {
		Star.mark!("aligned slice")
	}
	if case.before % 2 == 1 and case.units.len() >= 8 and case.after > 0 {
		match case.how {
			0 => Star.mark!("misaligned sublist")
			1 => Star.mark!("misaligned drop")
			_ => Star.mark!("misaligned split")
		}
	}
	Fuzz.keep
}

sample : U8, U64, U64 -> Case
sample = |how, before, len| {
	units = List.repeat(0.U64, len).map_with_index(|_, i| 0x1234_5678 + 0x101 * i)
	{ how, before, units, after: 8, far: U64.highest }
}

## Every way of slicing, at unit offsets that are misaligned and aligned for
## 16-byte vectors, of lengths around one and two vectors of each width.
slices : List(Fuzz.Example(Case))
slices = List.join([0.U64, 1, 3, 4, 7, 8, 15].map(|before|
	[3.U64, 4, 5, 7, 8, 9, 16, 17].map(|len|
		Fuzz.example({ name: "${len.to_str()} units after ${before.to_str()}", revision: "1", make: || sample((before + len).to_u8_wrap() % 3, before, len) }))))

property = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || sample(0, 0, 0) }),
		Fuzz.example({ name: "multiple-vectors", revision: "1", make: || sample(2, 15, 40) }),
		Fuzz.example({ name: "padding values", revision: "1", make: || { how: 1, before: 3, units: List.repeat(0xFFFF_FFFF, 9), after: 2, far: 9 } }),
	]
		.concat(slices),
	name: "simdLoadUnits",
	generator,
	test!,
	show: Str.inspect,
}).with_goals([
	"empty",
	"maximum index",
	"last U16x8",
	"last U32x4",
	"aligned slice",
	"misaligned sublist",
	"misaligned drop",
	"misaligned split",
	"mutant:reject-last",
	"mutant:reversed-lanes",
	"mutant:short-load",
	"mutant:clamp-to-end",
	"mutant:ignored-offset",
	"mutant:extra-allocation",
])

## Load every full vector of a list: linear in its length.
scan16 : List(U16) -> U64
scan16 = |units| {
	var $sum = 0.U64
	var $i = 0
	while $i + 8 <= units.len() {
		$sum = $sum + (U16x8.load_units(units, $i) ?? crash "in bounds").sum_lanes().to_u64()
		$i = $i + 8
	}
	$sum
}

## Load every full U32x4 vector of a list: linear in its length.
scan32 : List(U32) -> U64
scan32 = |units| {
	var $sum = 0.U64
	var $i = 0
	while $i + 4 <= units.len() {
		$sum = $sum + (U32x4.load_units(units, $i) ?? crash "in bounds").sum_lanes().to_u64()
		$i = $i + 4
	}
	$sum
}

target = Star.suite([
	property,
	Bench.workload({ name: "scan U16x8", cases: [1024, 4096, 16384, 65536], setup: |n| List.repeat(7.U16, n + 1).drop_first(1), run: scan16, max_growth: Linear }),
	Bench.workload({ name: "scan U32x4", cases: [1024, 4096, 16384, 65536], setup: |n| List.repeat(7.U32, n + 1).drop_first(1), run: scan32, max_growth: Linear }),
])
