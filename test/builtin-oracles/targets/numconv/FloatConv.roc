import pf.Fuzz
import pf.Star
import Exact
import Wide

## Float-to-integer conversions, checked against the exact integer part of
## the float's bits. Truncation, floor, ceiling and rounding (halfway values
## away from zero) are integer operations on `m * 2^e`, so the reference
## never rounds through a float.
FloatConv :: {}.{

	## `mode` 0 reads raw bits (the low 32 for F32); 1 is
	## `±((2^k + delta - 2) + quarter / 4)`, on and beside every integer
	## range edge (from 2^128 on, `±(2^k + (delta - 2) * 2^(k - 2))`); 2 is a small binary fraction `raw % 4096 / 2^(k % 14)`;
	## 3 is the float just below `±(2^(k % 64) + delta - 2 + 1/2)`.
	Input : { mode : U8, raw : U64, k : U8, delta : U8, quarter : U8, neg : Bool }

	generator : Fuzz.Generator(Input)
	generator = {
		mode: Fuzz.u8_in(0, 3),
		raw: Fuzz.u64,
		k: Fuzz.u8_in(0, 130),
		delta: Fuzz.u8_in(0, 4),
		quarter: Fuzz.u8_in(0, 3),
		neg: Fuzz.map(Fuzz.u8_in(0, 1), |b| b == 1),
	}.Fuzz

	valid : Input -> Bool
	valid = |input| input.mode <= 3 and input.k <= 130 and input.delta <= 4 and input.quarter <= 3

	near : U8, U8 -> U128
	near = |k, delta| {
		base = if (k >= 128) 0.U128 else (1.U128).shl_wrap(k)
		base.plus_wrap(delta.to_u128()).minus_wrap(2)
	}

	## The input's bits in the format.
	bits : Input, Exact.Fmt -> U64
	bits = |input, fmt| match input.mode {
		0 => input.raw.bitwise_and(Exact.low_mask(fmt.total))
		1 => {
			if input.k >= 128 {
				# `2^k + (delta - 2) * 2^(k - 2)`, beyond the reach of U128.
				Exact.round(input.neg, (input.delta + 2).to_u128(), (input.k - 2).to_i64(), Bool.False, fmt)
			} else if input.k >= 100 {
				# The quarter is far below the last bit; it only breaks ties.
				Exact.round(input.neg, near(input.k, input.delta), 0, input.quarter != 0, fmt)
			} else {
				Exact.round(input.neg, near(input.k, input.delta).shl_wrap(2).plus_wrap(input.quarter.to_u128()), -2, Bool.False, fmt)
			}
		}
		2 => Exact.round(input.neg, (input.raw % 4096).to_u128(), 0 - (input.k % 14).to_i64(), Bool.False, fmt)
		_ => {
			half = Exact.round(input.neg, near(input.k % 64, input.delta).shl_wrap(1) + 1, -1, Bool.False, fmt)
			# One step toward zero; zero itself stays.
			if (half.bitwise_and(Exact.low_mask(fmt.total - 1)) == 0) half else half - 1
		}
	}

	f32 : Input -> F32
	f32 = |input| F32.from_bits(bits(input, Exact.f32).to_u32_wrap())

	f64 : Input -> F64
	f64 = |input| F64.from_bits(bits(input, Exact.f64))

	raw : U64 -> Input
	raw = |b| { mode: 0, raw: b, k: 0, delta: 0, quarter: 0, neg: Bool.False }

	edge : Bool, U8, U8, U8 -> Input
	edge = |neg, k, delta, quarter| { mode: 1, raw: 0, k, delta, quarter, neg }

	below_half : Bool, U8, U8 -> Input
	below_half = |neg, k, delta| { mode: 3, raw: 0, k, delta, quarter: 0, neg }

	## Specials, and inputs on and beside the edges of every integer width.
	examples : List(Fuzz.Example(Input))
	examples = {
		specials = [
			("zero", raw(0)),
			("negative zero", raw(0x8000_0000_8000_0000)),
			("NaN", raw(0x7FF8_0000_7FC0_0000)),
			("negative NaN", raw(0xFFF8_0000_FFC0_0000)),
			("signalling NaN", raw(0x7FF0_0000_7F80_0001)),
			("infinity", raw(0x7FF0_0000_7F80_0000)),
			("negative infinity", raw(0xFFF0_0000_FF80_0000)),
			("largest finite", raw(0x7FEF_FFFF_7F7F_FFFF)),
			("smallest subnormal", raw(0x0000_0000_0000_0001)),
			("half", edge(Bool.False, 1, 0, 2)),
			("minus half", edge(Bool.True, 1, 0, 2)),
			("one and a half", edge(Bool.False, 0, 2, 2)),
			("minus two and a half", edge(Bool.True, 1, 2, 2)),
			("just below a half", below_half(Bool.False, 0, 1)),
			("just above minus a half", below_half(Bool.True, 0, 1)),
			("odd integer at the F64 precision limit", edge(Bool.False, 52, 3, 0)),
			("odd integer at the F32 precision limit", edge(Bool.False, 23, 3, 0)),
			("past 2^128", edge(Bool.False, 130, 0, 3)),
		]
		var $named = specials
		for k in [7, 8, 15, 16, 31, 32, 63, 64, 127, 128] {
			label = "2^${k.to_str()}"
			$named = $named.concat([
				("below ${label}", edge(Bool.False, k, 1, 2)),
				(label, edge(Bool.False, k, 2, 0)),
				("-${label}", edge(Bool.True, k, 2, 0)),
				("beyond -${label}", edge(Bool.True, k, 3, 0)),
			])
			if k < 100 {
				$named = $named.append(("-${label} - 1/2", edge(Bool.True, k, 2, 2)))
			}
		}
		$named.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input }))
	}

	Mode : [Trunc, Floor, Ceil, Round]

	## The integer the mode selects, its magnitude modulo 2^128, and whether
	## the true magnitude reaches 2^128.
	Whole : [NonFinite, Whole({ value : Wide.Value, big : Bool })]

	whole : U64, Exact.Fmt, Mode -> Whole
	whole = |b, fmt, mode| match Exact.classify(b, fmt) {
		Nan => NonFinite
		Inf(_) => NonFinite
		Num(f) => {
			m = f.m.to_u128()
			if f.e >= 0 {
				mag = if (f.e >= 128) 0 else m.shl_wrap(f.e.to_u8_wrap())
				Whole({ value: Wide.value(f.neg, mag), big: Exact.bit_length(m).to_i64() + f.e > 128 })
			} else {
				s = 0 - f.e
				kept = if (s >= 64) 0 else m.shr_zf_wrap(s.to_u8_wrap())
				fraction = if (s >= 64) m != 0 else m.bitwise_and((1.U128).shl_wrap(s.to_u8_wrap()) - 1) != 0
				half = s <= 64 and m.shr_zf_wrap((s - 1).to_u8_wrap()).bitwise_and(1) == 1
				up = match mode {
					Trunc => Bool.False
					Floor => f.neg and fraction
					Ceil => !f.neg and fraction
					Round => half
				}
				Whole({ value: Wide.value(f.neg, if (up) kept + 1 else kept), big: Bool.False })
			}
		}
	}

	Kind : [Try, Wrap]

	Obs : { name : Str, kind : Kind, mode : Mode, fmt : Exact.Fmt, dest : Wide.Type, got : Try(Wide.Value, [OutOfRange]) }

	tried : Str, Mode, Exact.Fmt, Wide.Type, Try(Wide.Value, [OutOfRange]) -> Obs
	tried = |name, mode, fmt, dest, got| { name, kind: Try, mode, fmt, dest, got }

	wrapped : Str, Exact.Fmt, Wide.Type, Wide.Value -> Obs
	wrapped = |name, fmt, dest, v| { name, kind: Wrap, mode: Trunc, fmt, dest, got: Ok(v) }

	expected : Obs, Whole -> Try(Wide.Value, [OutOfRange])
	expected = |o, w| match (o.kind, w) {
		(Try, NonFinite) => Err(OutOfRange)
		(Wrap, NonFinite) => Ok(Wide.zero)
		(Try, Whole(x)) => if (!x.big and Wide.fits(x.value, o.dest)) Ok(x.value) else Err(OutOfRange)
		(Wrap, Whole(x)) => Ok(Wide.wrap(x.value, o.dest))
	}

	show_try : Try(Wide.Value, [OutOfRange]) -> Str
	show_try = |t| match t {
		Ok(v) => "Ok(${Wide.show(v)})"
		Err(_) => "Err(OutOfRange)"
	}

	kill! : Str, Obs, Whole, Try(Wide.Value, [OutOfRange]) => {}
	kill! = |goal, o, w, mutated| {
		if mutated != expected(o, w) {
			if mutated == o.got {
				crash "${goal} went undetected for ${o.fmt.name}.${o.name}"
			}
			Star.mark!(goal)
		}
	}

	goals : List(Obs) -> List(Str)
	goals = |obs| {
		per = obs.map(
			|o| match o.kind {
				Try => ["${o.fmt.name}.${o.name} ok", "${o.fmt.name}.${o.name} out of range", "${o.fmt.name}.${o.name} non-finite"]
				Wrap => ["${o.fmt.name}.${o.name} preserved", "${o.fmt.name}.${o.name} wrapped", "${o.fmt.name}.${o.name} non-finite"]
			},
		)
		modes = obs.map(|o| o.mode)
		var $out = per.join().concat(["mutant:allocating conversion", "mutant:non-finite result", "mutant:wrong direction", "mutant:try wraps"])
		if modes.contains(Trunc) and obs.any(|o| o.kind == Wrap) {
			$out = $out.append("mutant:wrap saturates")
		}
		if obs.any(|o| o.kind == Try and !o.dest.signed) {
			$out = $out.append("mutant:negative fraction rejected")
		}
		if modes.contains(Round) {
			$out = $out.append("mutant:round through addition")
		}
		$out
	}

	check! : U64, List(Obs) => {}
	check! = |b, obs| {
		for o in obs {
			fb = if (o.fmt == Exact.f32) b.bitwise_and(0xFFFF_FFFF) else b
			w = whole(fb, o.fmt, o.mode)
			want = expected(o, w)
			label = "${o.fmt.name}.${o.name}"
			if o.got != want {
				crash "${label}(bits ${fb.to_str()}): expected ${show_try(want)}, got ${show_try(o.got)}"
			}
			match w {
				NonFinite => {
					Star.mark!("${label} non-finite")
					kill!("mutant:non-finite result", o, w, if (o.kind == Try) Ok(Wide.max(o.dest)) else Ok(Wide.max(o.dest)))
				}
				Whole(x) => {
					fits = !x.big and Wide.fits(x.value, o.dest)
					Star.mark!(
						match (o.kind, fits) {
							(Try, Bool.True) => "${label} ok"
							(Try, Bool.False) => "${label} out of range"
							(Wrap, Bool.True) => "${label} preserved"
							(Wrap, Bool.False) => "${label} wrapped"
						},
					)
					# Rounding in the other direction from the mode's.
					other = match o.mode {
						Trunc => Round
						Floor => Ceil
						Ceil => Floor
						Round => Trunc
					}
					match whole(fb, o.fmt, other) {
						Whole(y) if !y.big and Wide.fits(y.value, o.dest) and y.value != x.value => kill!("mutant:wrong direction", o, w, Ok(y.value))
						_ => {}
					}
					if o.kind == Try and !fits {
						kill!("mutant:try wraps", o, w, Ok(Wide.wrap(x.value, o.dest)))
					}
					if o.kind == Wrap and !fits {
						kill!("mutant:wrap saturates", o, w, Ok(Wide.saturate(x.value, o.dest)))
					}
					# Rejecting a negative input whose integer part is zero.
					if o.kind == Try and !o.dest.signed and x.value == Wide.zero {
						match Exact.classify(fb, o.fmt) {
							Num(f) if f.neg => kill!("mutant:negative fraction rejected", o, w, Err(OutOfRange))
							_ => {}
						}
					}
					# `floor(x + 0.5)` in float arithmetic, the classic rounding defect.
					if o.mode == Round {
						match Exact.classify(fb, o.fmt) {
							Num(f) => {
								m = f.m.to_u128()
								naive = if f.e < 0 and f.e >= -64 {
									# The float sum rounds the half into the last kept bit.
									s = (0 - f.e).to_u8_wrap()
									summed = Exact.round(f.neg, m + (1.U128).shl_wrap(s - 1), f.e, Bool.False, o.fmt)
									match whole(summed, o.fmt, Trunc) {
										Whole(z) => if (!z.big and Wide.fits(z.value, o.dest)) Ok(z.value) else Err(OutOfRange)
										NonFinite => Err(OutOfRange)
									}
								} else {
									want
								}
								kill!("mutant:round through addition", o, w, naive)
							}
							_ => {}
						}
					}
				}
			}
		}
	}
}
