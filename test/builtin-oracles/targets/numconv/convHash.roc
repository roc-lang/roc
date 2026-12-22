app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import Probe
import Wide

## `to_hash` of every number type agrees on equal values, so a `Set` or
## `Dict` finds a key however its value was produced. `Hasher` is opaque,
## so the agreement is observed through set membership: the set holds one
## value, among unequal fillers at several table sizes, and must find an
## equal value built another way. Integers and `Dec` are rebuilt bit by bit
## through the `Wide` model; floats pair `0.0` with `-0.0`, and (through a
## key whose equality treats every NaN as one value) NaNs of different sign
## and payload, which `Hasher.write_f32` and `write_f64` promise to hash
## alike.
##
## The mutant keys hash the same values the way a broken `to_hash` would and
## must be caught missing from the set at some table size.
##
## `mode` 0 reads raw bits, 1 is a zero, 2 a NaN, 3 a small integer.
Input : { mode : U8, raw : U64, hi : U64, other : U64 }

generator : Fuzz.Generator(Input)
generator = { mode: Fuzz.u8_in(0, 3), raw: Fuzz.u64, hi: Fuzz.u64, other: Fuzz.u64 }.Fuzz

sizes : List(U64)
sizes = [0, 3, 12, 40]

golden : U64
golden = 0x9E37_79B9_7F4A_7C15

## A key whose equality makes every NaN one value; its hash is the
## builtin's.
Nan32 := { value : F32 }.{
	is_eq : Nan32, Nan32 -> Bool
	is_eq = |a, b| (a.value.is_nan() and b.value.is_nan()) or a.value == b.value

	to_hash : Nan32, Hasher -> Hasher
	to_hash = |k, hasher| k.value.to_hash(hasher)
}

Nan64 := { value : F64 }.{
	is_eq : Nan64, Nan64 -> Bool
	is_eq = |a, b| (a.value.is_nan() and b.value.is_nan()) or a.value == b.value

	to_hash : Nan64, Hasher -> Hasher
	to_hash = |k, hasher| k.value.to_hash(hasher)
}

## Mutant: hash the raw bits, so the zeros and the NaNs all differ.
RawBits := { value : F64 }.{
	is_eq : RawBits, RawBits -> Bool
	is_eq = |a, b| (a.value.is_nan() and b.value.is_nan()) or a.value == b.value

	to_hash : RawBits, Hasher -> Hasher
	to_hash = |k, hasher| k.value.to_bits().to_hash(hasher)
}

## Mutant: fold the zeros together but keep each NaN's payload. `to_bits`
## canonicalizes NaNs, so the key carries the bits the float was made from,
## as the builtin hasher sees them.
NanPayload := { value : F64, bits : U64 }.{
	is_eq : NanPayload, NanPayload -> Bool
	is_eq = |a, b| (a.value.is_nan() and b.value.is_nan()) or a.value == b.value

	to_hash : NanPayload, Hasher -> Hasher
	to_hash = |k, hasher| if (k.value == 0) (0.U64).to_hash(hasher) else k.bits.to_hash(hasher)
}

## Mutant: fold the zeros and the payloads but keep the NaN's sign.
NanSign := { value : F64, bits : U64 }.{
	is_eq : NanSign, NanSign -> Bool
	is_eq = |a, b| (a.value.is_nan() and b.value.is_nan()) or a.value == b.value

	to_hash : NanSign, Hasher -> Hasher
	to_hash = |k, hasher| if (k.value == 0) (0.U64).to_hash(hasher) else if (k.value.is_nan()) k.bits.shr_zf_wrap(63).to_hash(hasher) else k.bits.to_hash(hasher)
}

## Mutant: hash a narrow signed integer through a register whose upper
## bits depend on how the value was produced, sign- or zero-extended.
Widened := { value : I8, signed : Bool }.{
	is_eq : Widened, Widened -> Bool
	is_eq = |a, b| a.value == b.value

	to_hash : Widened, Hasher -> Hasher
	to_hash = |k, hasher| if (k.signed) k.value.to_i64().to_hash(hasher) else Wide.pattern(Wide.of_i8(k.value)).to_hash(hasher)
}

## Whether the set of fillers and `a` finds `b`, at every table size.
found! : Str, a, a, List(a) => Bool where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
found! = |label, a, b, fillers| {
	var $all = Bool.True
	for n in sizes {
		set = Set.from_list(fillers.keep_if(|f| f != a).take_first(n).append(a))
		# The label exists before the baseline is read.
		name = "${label} lookup"
		before = Star.live_alloc_count!()
		{ value: hit, stats } = Star.measure!(name, || set.contains(b))
		Probe.check!(name, Probe.none, stats)
		Probe.baseline!(name, before)
		# The set outlives the measured lookup, so its release is not counted there.
		if !set.contains(a) or set.is_empty() {
			crash "${label}: the set lost its member"
		}
		$all = $all and hit
	}
	$all
}

agree! : Str, a, a, List(a) => {} where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
agree! = |label, a, b, fillers| {
	if !found!(label, a, b, fillers) {
		crash "${label}: an equal value was missing from the set"
	}
	if Set.from_list([a, b]).len() != 1 {
		crash "${label}: two equal values made two set entries"
	}
}

Salted(a) := { salt : U64, inner : a }.{
	is_eq : Salted(a), Salted(a) -> Bool
		where [a.is_eq : a, a -> Bool]
	is_eq = |x, y| x.inner == y.inner

	to_hash : Salted(a), Hasher -> Hasher
		where [a.to_hash : a, Hasher -> Hasher]
	to_hash = |x, hasher| x.inner.to_hash(Hasher.write_u64(hasher, x.salt))
}

salts : List(U64)
salts = List.from_iter((0.U64).until(64).iter())

salted_agreements : a, a -> U64 where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
salted_agreements = |a, b|
	salts.fold(
		0,
		|count, salt| {
			table = Set.single(Salted.{ salt, inner: a })
			if (table.contains(Salted.{ salt, inner: b })) count + 1 else count
		},
	)

judge_salted : U64 -> [Distinct, Colliding]
judge_salted = |count| if (count < 16) Distinct else Colliding

## A mutant key must differ across 64 salted trials.
caught! : Str, a, a => {} where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
caught! = |goal, a, b| {
	count = salted_agreements(a, b)
	if judge_salted(count) != Distinct {
		crash "${goal} went undetected (${count.to_str()}/64 salted agreements)"
	}
	Star.mark!(goal)
}

spread : Input, U64 -> List(U64)
spread = |input, count| {
	var $out = []
	for i in (1.U64).to(count) {
		$out = $out.append(input.raw.plus_wrap(i.times_wrap(golden)))
	}
	$out
}

## The 64-bit pattern a mode stands for.
source : Input -> U64
source = |input| match input.mode {
	0 => input.raw
	3 => input.raw % 512
	_ => input.raw
}

ints! : Input => {}
ints! = |input| {
	r = source(input)
	p = Wide.join(input.hi, r)
	pool = spread(input, 40)
	agree!("U8", r.to_u8_wrap(), Wide.to_u8(Wide.from_pattern(p, Wide.u8)), pool.map(|x| x.to_u8_wrap()))
	agree!("I8", r.to_i8_wrap(), Wide.to_i8(Wide.from_pattern(p, Wide.i8)), pool.map(|x| x.to_i8_wrap()))
	agree!("U16", r.to_u16_wrap(), Wide.to_u16(Wide.from_pattern(p, Wide.u16)), pool.map(|x| x.to_u16_wrap()))
	agree!("I16", r.to_i16_wrap(), Wide.to_i16(Wide.from_pattern(p, Wide.i16)), pool.map(|x| x.to_i16_wrap()))
	agree!("U32", r.to_u32_wrap(), Wide.to_u32(Wide.from_pattern(p, Wide.u32)), pool.map(|x| x.to_u32_wrap()))
	agree!("I32", r.to_i32_wrap(), Wide.to_i32(Wide.from_pattern(p, Wide.i32)), pool.map(|x| x.to_i32_wrap()))
	agree!("U64", r, Wide.to_u64(Wide.from_pattern(p, Wide.u64)), pool)
	agree!("I64", r.to_i64_wrap(), Wide.to_i64(Wide.from_pattern(p, Wide.i64)), pool.map(|x| x.to_i64_wrap()))
	wide_pool = pool.map(|x| Wide.join(x.shl_wrap(17).bitwise_or(x.shr_zf_wrap(47)), x))
	agree!("U128", Wide.join(input.hi, r), Wide.to_u128(Wide.from_pattern(p, Wide.u128)), wide_pool)
	agree!("I128", Wide.join(input.hi, r).to_i128_wrap(), Wide.to_i128(Wide.from_pattern(p, Wide.i128)), wide_pool.map(|x| x.to_i128_wrap()))
	attos = Wide.join(input.hi, r).to_i128_wrap()
	agree!("Dec", Dec.from_attos(attos), Dec.from_attos(Wide.to_i128(Wide.from_pattern(p, Wide.i128))), wide_pool.map(|x| Dec.from_attos(x.to_i128_wrap())))
	narrow = r.to_i8_wrap()
	Star.mark!(if (narrow < 0) "negative integers" else "nonnegative integers")
	if narrow < 0 {
		caught!("mutant:width-dependent hash", Widened.{ value: narrow, signed: Bool.True }, Widened.{ value: Wide.to_i8(Wide.from_pattern(p, Wide.i8)), signed: Bool.False })
	}
}

## A second bit pattern for the same float value: the other zero, or
## another NaN.
twin32 : U32, U32 -> U32
twin32 = |bits, other| {
	magnitude = bits.bitwise_and(0x7FFF_FFFF)
	if magnitude == 0 {
		bits.bitwise_xor(0x8000_0000)
	} else if magnitude > 0x7F80_0000 {
		(0x7FC0_0000.U32).bitwise_or(other.bitwise_and(0x803F_FFFF))
	} else {
		bits
	}
}

twin64 : U64, U64 -> U64
twin64 = |bits, other| {
	magnitude = bits.bitwise_and(0x7FFF_FFFF_FFFF_FFFF)
	if magnitude == 0 {
		bits.bitwise_xor(0x8000_0000_0000_0000)
	} else if magnitude > 0x7FF0_0000_0000_0000 {
		(0x7FF8_0000_0000_0000.U64).bitwise_or(other.bitwise_and(0x8007_FFFF_FFFF_FFFF))
	} else {
		bits
	}
}

floats! : Input => {}
floats! = |input| {
	b64 = match input.mode {
		1 => input.raw.bitwise_and(0x8000_0000_0000_0000)
		2 => (0x7FF8_0000_0000_0000.U64).bitwise_or(input.raw.bitwise_and(0x8007_FFFF_FFFF_FFFF))
		3 => (input.raw % 512).to_f64().to_bits()
		_ => input.raw
	}
	b32 = match input.mode {
		1 => b64.shr_zf_wrap(32).to_u32_wrap()
		2 => (0x7FC0_0000.U32).bitwise_or(b64.shr_zf_wrap(32).to_u32_wrap().bitwise_and(0x803F_FFFF)).bitwise_or(input.raw.to_u32_wrap().bitwise_and(0x3F))
		3 => (input.raw % 512).to_f32().to_bits()
		_ => input.raw.to_u32_wrap()
	}
	pool = spread(input, 40)
	a32 = F32.from_bits(b32)
	c32 = F32.from_bits(twin32(b32, input.other.to_u32_wrap()))
	a64 = F64.from_bits(b64)
	d64 = twin64(b64, input.other)
	c64 = F64.from_bits(d64)
	fillers32 = pool.map(|x| F32.from_bits(x.to_u32_wrap()))
	fillers64 = pool.map(F64.from_bits)
	if a32.is_nan() {
		agree!("F32 NaN", Nan32.{ value: a32 }, Nan32.{ value: c32 }, fillers32.map(|f| Nan32.{ value: f }))
	} else {
		agree!("F32", a32, c32, fillers32)
	}
	if a64.is_nan() {
		Star.mark!("NaN")
		agree!("F64 NaN", Nan64.{ value: a64 }, Nan64.{ value: c64 }, fillers64.map(|f| Nan64.{ value: f }))
		if b64.shr_zf_wrap(63) != d64.shr_zf_wrap(63) {
			Star.mark!("NaNs of both signs")
			caught!("mutant:NaN sign hashed", NanSign.{ value: a64, bits: b64 }, NanSign.{ value: c64, bits: d64 })
		}
		if b64.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) != d64.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) {
			Star.mark!("NaNs of two payloads")
			caught!("mutant:NaN payload hashed", NanPayload.{ value: a64, bits: b64 }, NanPayload.{ value: c64, bits: d64 })
		}
	} else {
		agree!("F64", a64, c64, fillers64)
		if a64 == 0 {
			Star.mark!("both zeros")
			caught!("mutant:sign of zero hashed", RawBits.{ value: a64 }, RawBits.{ value: c64 })
		} else {
			Star.mark!("nonzero float")
		}
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.mode > 3 {
		return Fuzz.reject
	}
	ints!(input)
	floats!(input)
	Fuzz.keep
}

example : Str, U8, U64, U64, U64 -> Fuzz.Example(Input)
example = |name, mode, raw, hi, other| Fuzz.example({ name, revision: "1", make: || { mode, raw, hi, other } })

target = Fuzz.target_with!({
	name: "convHash",
	generator,
	examples: [
		example("zero", 1, 0, 0, 0),
		example("negative zero", 1, 0x8000_0000_0000_0000, U64.highest, 0),
		example("quiet NaN against a payload", 2, 0, 0, 0x0000_0000_0000_0001),
		example("negative NaN against positive", 2, 0x8000_0000_0000_0000, 0, 0x0000_0000_0000_0005),
		example("all ones", 0, U64.highest, U64.highest, 7),
		example("sign bits", 0, 0x8000_0000_0000_0080, 0x8000_0000_0000_0000, 0),
		example("small", 3, 255, 0, 0),
	],
	test!,
	show: Str.inspect,
}).with_goals([
	"negative integers",
	"nonnegative integers",
	"NaN",
	"NaNs of both signs",
	"NaNs of two payloads",
	"both zeros",
	"nonzero float",
	"mutant:width-dependent hash",
	"mutant:NaN sign hashed",
	"mutant:NaN payload hashed",
	"mutant:sign of zero hashed",
])
