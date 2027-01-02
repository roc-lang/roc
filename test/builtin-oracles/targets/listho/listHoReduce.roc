app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe

## List.sum, min and max for every integer width, F32, F64, Dec and a
## custom item type.
##
## Integer references are exact I128 arithmetic over values scaled so that
## 40 of them cannot overflow the item type. min and max also see each
## type's lowest and highest values. List.min and List.max are documented as
## working for any type with `min` and `max`; Builtin.roc folds them from the
## first item with `best.min(item)`. For floats that fold is pinned here as
## written: strict comparisons first, the NaN branches second and a bitwise
## OR/AND on ties, so a NaN item or accumulator is replaced by the other
## operand (as IEEE minNum does), and a tie between -0.0 and 0.0 keeps -0.0
## for min and +0.0 for max. Results are compared bit for bit, with every NaN
## equal.
##
## sum's documented contract is checked with Tally, whose `plus` is neither
## commutative nor associative and whose `default` is distinctive: `default`
## is used only for an empty list, a single item comes back unchanged, and
## summing starts at the first item and runs left to right. Float sums are
## the same left fold of IEEE additions. None of the three requests memory.
Input : { keys : List(U8) }

Tally := { value : U64 }.{
	plus : Tally, Tally -> Tally
	plus = |a, b| Tally.{ value: a.value.times_wrap(31).plus_wrap(b.value.times_wrap(7)).plus_wrap(1) }

	default : () -> Tally
	default = || Tally.{ value: 4242 }

	is_eq : Tally, Tally -> Bool
	is_eq = |a, b| a.value == b.value

	of : U8, U64 -> Tally
	of = |k, _| Tally.{ value: k.to_u64() + 1 }

	raw : Tally -> U64
	raw = |t| t.value
}

## The items made from the keys.
values : List(U8), (U8 -> t) -> List(t)
values = |keys, make| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		$out = $out.append(make(keys.get($i) ?? crash "values index"))
		$i = $i + 1
	}
	$out
}

## A left fold from the first item, or Err when there is none.
fold_first : List(t), (t, t -> t) -> Try(t, [ListWasEmpty])
fold_first = |items, step| {
	var $best = match items.get(0) {
		Ok(first) => first
		Err(_) => return Err(ListWasEmpty)
	}
	var $i = 1
	while $i < items.len() {
		$best = step($best, items.get($i) ?? crash "fold_first index")
		$i = $i + 1
	}
	Ok($best)
}

wide_sum : List(t), (t -> I128) -> I128
wide_sum = |items, exact| {
	var $total = 0
	var $i = 0
	while $i < items.len() {
		$total = $total + exact(items.get($i) ?? crash "wide_sum index")
		$i = $i + 1
	}
	$total
}

smaller : I128, I128 -> I128
smaller = |a, b| if (b < a) b else a

larger : I128, I128 -> I128
larger = |a, b| if (b > a) b else a

ordered : Try(t, [ListWasEmpty]), (t -> I128) -> Try(I128, [ListWasEmpty])
ordered = |result, order| match result {
	Ok(v) => Ok(order(v))
	Err(e) => Err(e)
}

reduce_case : Str, List(U8), ListHoProbe.Shape, (U8 -> t), t, (List(t) -> r), r -> ListHoProbe.Case(t, r)
reduce_case = |label, keys, shape, make, pad, op, expected| {
	label,
	keys,
	shape,
	make: |k, _| make(k),
	pad,
	heap: ListHoProbe.heap_none,
	op,
	expected,
	storage: ListHoProbe.borrowed,
	owned: 0,
	limit: 0,
}

## `small` keeps 40 items within the type for sum; `extreme` maps byte 0 to
## the lowest value and byte 255 to the highest. `exact` converts a value
## for summing and `order` maps it to I128 preserving order.
ints! : Str, List(U8), (U8 -> t), (U8 -> t), (t -> I128), (t -> I128) => {}
	where [t.plus : t, t -> t, t.default : () -> t, t.min : t, t -> t, t.max : t, t -> t, t.is_eq : t, t -> Bool]
ints! = |label, keys, small, extreme, exact, order| {
	total = wide_sum(values(keys, small), exact)
	ranked = values(keys, |k| order(extreme(k)))
	least = fold_first(ranked, smaller)
	most = fold_first(ranked, larger)
	for shape in ListHoProbe.shapes {
		_ = ListHoProbe.run!(reduce_case("sum ${label}", keys, shape, small, small(0), |xs| exact(xs.sum()), total))
		_ = ListHoProbe.run!(reduce_case("min ${label}", keys, shape, extreme, extreme(0), |xs| ordered(xs.min(), order), least))
		_ = ListHoProbe.run!(reduce_case("max ${label}", keys, shape, extreme, extreme(0), |xs| ordered(xs.max(), order), most))
	}
}

## Bits with every NaN made equal.
canonical64 : F64 -> U64
canonical64 = |x| if (x.is_nan()) 0x7FF8000000000000 else x.to_bits()

canonical32 : F32 -> U64
canonical32 = |x| if (x.is_nan()) 0x7FC00000 else x.to_bits().to_u64()

bits_of : Try(t, [ListWasEmpty]), (t -> U64) -> Try(U64, [ListWasEmpty])
bits_of = |result, bits| match result {
	Ok(v) => Ok(bits(v))
	Err(e) => Err(e)
}

## The pinned F64 steps, mirroring `F64.min` and `F64.max` as Builtin.roc
## writes them: strict comparisons first, the NaN branches second, and a
## bitwise OR/AND so a tie keeps -0.0 for min and +0.0 for max.
min64 : F64, F64 -> F64
min64 = |best, item|
	if best < item {
		best
	} else if best > item {
		item
	} else if best.is_nan() {
		item
	} else if item.is_nan() {
		best
	} else {
		F64.from_bits(best.to_bits().bitwise_or(item.to_bits()))
	}

max64 : F64, F64 -> F64
max64 = |best, item|
	if best > item {
		best
	} else if best < item {
		item
	} else if best.is_nan() {
		item
	} else if item.is_nan() {
		best
	} else {
		F64.from_bits(best.to_bits().bitwise_and(item.to_bits()))
	}

## The same steps for F32.
min32 : F32, F32 -> F32
min32 = |best, item|
	if best < item {
		best
	} else if best > item {
		item
	} else if best.is_nan() {
		item
	} else if item.is_nan() {
		best
	} else {
		F32.from_bits(best.to_bits().bitwise_or(item.to_bits()))
	}

max32 : F32, F32 -> F32
max32 = |best, item|
	if best > item {
		best
	} else if best < item {
		item
	} else if best.is_nan() {
		item
	} else if item.is_nan() {
		best
	} else {
		F32.from_bits(best.to_bits().bitwise_and(item.to_bits()))
	}

## Bytes 250 to 254 give NaN, infinity, negative infinity, -0.0 and 0.0;
## 0 and 255 give the lowest and highest finite values.
floats! : Str, List(U8), (U8 -> t), (t -> U64), (t, t -> t), (t, t -> t), (t, t -> t) => {}
	where [t.plus : t, t -> t, t.default : () -> t, t.min : t, t -> t, t.max : t, t -> t, t.is_eq : t, t -> Bool]
floats! = |label, keys, make, bits, add, min_step, max_step| {
	items = values(keys, make)
	total = bits(fold_first(items, add) ?? make(254))
	least = bits_of(fold_first(items, min_step), bits)
	most = bits_of(fold_first(items, max_step), bits)
	for shape in ListHoProbe.shapes {
		float_run!("sum ${label}", keys, shape, make, bits, |xs| bits(xs.sum()), total)
		float_run!("min ${label}", keys, shape, make, bits, |xs| bits_of(xs.min(), bits), least)
		float_run!("max ${label}", keys, shape, make, bits, |xs| bits_of(xs.max(), bits), most)
	}
}

## ListHoProbe.run! for float items, whose retained alias is compared bit
## for bit because a NaN item never equals itself.
float_run! : Str, List(U8), ListHoProbe.Shape, (U8 -> t), (t -> U64), (List(t) -> r), r => {} where [r.is_eq : r, r -> Bool]
float_run! = |label, keys, shape, make, bits, op, expected| {
	item = |k, _| make(k)
	expected_keep = ListHoProbe.snapshot(keys, item, make(1), shape).map(bits)
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, item, make(1), shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	result = Star.measure!(label, || op(input))
	now = Star.live_alloc_count!()
	what = || "${label} on a ${ListHoProbe.name(shape)} list of ${keys.len().to_str()}"
	if result.value != expected {
		crash "${what()}: wrong result"
	}
	ListHoProbe.live!(base, now, ListHoProbe.kept(keep, ListHoProbe.heap_none), what)
	if keep.map(bits) != expected_keep {
		crash "${what()}: the retained alias changed"
	}
	ListHoProbe.calls!(label, 0, result.stats)
}

f64_of : U8 -> F64
f64_of = |k| match k {
	250 => F64.nan
	251 => F64.infinity
	252 => F64.infinity.negate()
	253 => F64.from_bits(0x8000000000000000)
	254 => 0.0
	255 => F64.highest
	0 => F64.lowest
	_ => (k.to_i64() - 128).to_f64() / 8.0
}

f32_of : U8 -> F32
f32_of = |k| match k {
	250 => F32.nan
	251 => F32.infinity
	252 => F32.infinity.negate()
	253 => F32.from_bits(0x80000000)
	254 => 0.0
	255 => F32.highest
	0 => F32.lowest
	_ => (k.to_i32() - 128).to_f32() / 8.0
}

dec_small : U8 -> Dec
dec_small = |k| Dec.from_attos((k.to_i128() - 128) * 10000000000000000)

dec_extreme : U8 -> Dec
dec_extreme = |k| match k {
	0 => Dec.lowest
	255 => Dec.highest
	_ => dec_small(k)
}

tally! : List(U8) => {}
tally! = |keys| {
	items = values(keys, |k| Tally.of(k, 0))
	expected = fold_first(items, Tally.plus) ?? Tally.default()
	for shape in ListHoProbe.shapes {
		_ = ListHoProbe.run!(reduce_case("sum Tally", keys, shape, |k| Tally.of(k, 0), Tally.default(), |xs| Tally.raw(xs.sum()), Tally.raw(expected)))
	}
	match keys.len() {
		0 => Star.mark!("default for empty")
		1 => Star.mark!("singleton unchanged")
		_ => Star.mark!("left fold from the first item")
	}
}

holds : List(U8), U8 -> Bool
holds = |keys, k| {
	var $i = 0
	while $i < keys.len() {
		if keys.get($i) == Ok(k) {
			return True
		}
		$i = $i + 1
	}
	False
}

witnesses! : Input => {}
witnesses! = |{ keys }| {
	items = values(keys, |k| Tally.of(k, 0))
	expected = fold_first(items, Tally.plus) ?? Tally.default()
	if !items.is_empty() {
		started = fold_first([Tally.default()].concat(items), Tally.plus) ?? Tally.default()
		if started == expected {
			crash "summing from default went undetected"
		}
		Star.mark!("mutant:sum from default")
	}
	if items.len() >= 3 {
		# A right fold agrees with the left fold only on rare items.
		right = fold_first(values(reverse_bytes(keys), |k| Tally.of(k, 0)), |acc, item| Tally.plus(item, acc)) ?? Tally.default()
		if right != expected {
			Star.mark!("mutant:right fold")
		}
	}
	ranked = values(keys, |k| k.to_i128())
	if fold_first(ranked, smaller) != fold_first(ranked, larger) {
		if fold_first(ranked, larger) == fold_first(ranked, smaller) {
			crash "min answering max went undetected"
		}
		Star.mark!("mutant:min as max")
	}
	if keys.is_empty() {
		if Ok(0.I128) == fold_first(ranked, smaller) {
			crash "a default for an empty min went undetected"
		}
		Star.mark!("mutant:empty min default")
	}
	if holds(keys, 250) and keys.len() >= 2 {
		# A NaN item replacing the accumulator, as the old fold did, differs
		# from the pinned minNum-style fold.
		floats = values(keys, f64_of)
		pinned = bits_of(fold_first(floats, min64), canonical64)
		replacing = bits_of(fold_first(floats, |best, item| if (best < item) best else item), canonical64)
		if pinned != replacing {
			Star.mark!("mutant:NaN replaces")
		}
	}
}

reverse_bytes : List(U8) -> List(U8)
reverse_bytes = |keys| {
	var $out = []
	var $i = keys.len()
	while $i > 0 {
		$i = $i - 1
		$out = $out.append(keys.get($i) ?? crash "reverse_bytes index")
	}
	$out
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys } = input
	if keys.len() > 40 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	ints!("U8", keys, |k| k % 6, |k| k, U8.to_i128, U8.to_i128)
	ints!("I8", keys, |k| (k % 7).to_i8_wrap() - 3, |k| k.to_i8_wrap(), I8.to_i128, I8.to_i128)
	ints!("U16", keys, |k| k.to_u16(), |k| if (k == 255) U16.highest else k.to_u16(), U16.to_i128, U16.to_i128)
	ints!("I16", keys, |k| k.to_i16() - 128, |k| if (k == 0) I16.lowest else if (k == 255) I16.highest else k.to_i16() - 128, I16.to_i128, I16.to_i128)
	ints!("U32", keys, |k| k.to_u32().shl_wrap(18), |k| if (k == 255) U32.highest else k.to_u32().shl_wrap(18), U32.to_i128, U32.to_i128)
	ints!("I32", keys, |k| (k.to_i32() - 128).shl_wrap(17), |k| if (k == 0) I32.lowest else if (k == 255) I32.highest else (k.to_i32() - 128).shl_wrap(17), I32.to_i128, I32.to_i128)
	ints!("U64", keys, |k| k.to_u64().shl_wrap(50), |k| if (k == 255) U64.highest else k.to_u64().shl_wrap(50), U64.to_i128, U64.to_i128)
	ints!("I64", keys, |k| (k.to_i64() - 128).shl_wrap(50), |k| if (k == 0) I64.lowest else if (k == 255) I64.highest else (k.to_i64() - 128).shl_wrap(50), I64.to_i128, I64.to_i128)
	ints!("U128", keys, |k| k.to_u128().shl_wrap(110), |k| if (k == 255) U128.highest else k.to_u128().shl_wrap(110), U128.to_i128_wrap, |x| x.to_i128_wrap().bitwise_xor(I128.lowest))
	ints!("I128", keys, |k| (k.to_i128() - 128).shl_wrap(110), |k| if (k == 0) I128.lowest else if (k == 255) I128.highest else (k.to_i128() - 128).shl_wrap(110), |x| x, |x| x)
	ints!("Dec", keys, dec_small, dec_extreme, Dec.to_attos, Dec.to_attos)
	floats!("F64", keys, f64_of, canonical64, |a, b| a + b, min64, max64)
	floats!("F32", keys, f32_of, canonical32, |a, b| a + b, min32, max32)
	tally!(keys)
	ListHoProbe.settled!(base, || "sum, min and max")
	if holds(keys, 0) and holds(keys, 255) {
		Star.mark!("integer extremes")
	}
	if holds(keys, 250) {
		Star.mark!("NaN item")
	}
	if holds(keys, 253) and holds(keys, 254) {
		Star.mark!("signed zeros")
	}
	if holds(keys, 251) and holds(keys, 252) {
		Star.mark!("opposite infinities")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8) -> Fuzz.Example(Input)
example = |name, keys| Fuzz.example({ name, revision: "1", make: || { keys: keys } })

property = Fuzz.target_with!({
	name: "listHoReduce",
	generator: Fuzz.map(ListHoProbe.small, |keys| { keys: keys }),
	test!,
	show: Str.inspect,
	examples: [
		example("empty", []),
		example("singleton", [77]),
		example("extremes", [0, 255]),
		example("extremes reversed", [255, 0, 128]),
		example("NaN first", [250, 1, 200]),
		example("NaN last", [1, 200, 250]),
		example("negative zero first", [253, 254]),
		example("zero first", [254, 253]),
		example("opposite infinities", [251, 9, 252]),
		example("highest overflows", [255, 255]),
		example("overflow then cancel", [255, 255, 0]),
		example("all equal", List.repeat(129, 40)),
		example("ramp", ListHoProbe.ramp(40, 7)),
	],
}).with_goals([
	"default for empty",
	"singleton unchanged",
	"left fold from the first item",
	"integer extremes",
	"NaN item",
	"signed zeros",
	"opposite infinities",
	"mutant:sum from default",
	"mutant:right fold",
	"mutant:min as max",
	"mutant:empty min default",
	"mutant:NaN replaces",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "sum", cases: ListHoProbe.sizes, setup: numbers, run: List.sum, max_growth: Linear }),
	Bench.workload({ name: "min", cases: ListHoProbe.sizes, setup: numbers, run: List.min, max_growth: Linear }),
	Bench.workload({ name: "max", cases: ListHoProbe.sizes, setup: numbers, run: List.max, max_growth: Linear }),
])
