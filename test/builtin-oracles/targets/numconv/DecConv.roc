import pf.Fuzz
import pf.Star
import Wide

## `Dec` conversions, checked on its exact scaled integer: a `Dec` is a
## count of attos (10^-18). The whole part, floor, ceiling and rounding
## (halfway values away from zero) come from unsigned division of the
## magnitude, never from the builtin's signed division.
DecConv :: {}.{
	scale : U128
	scale = 1_000_000_000_000_000_000

	## `mode` 0 reads `hi`/`lo` as raw attos. Mode 1 is
	## `±((2^k + delta - 2) + fraction)` with the fraction chosen by
	## `fraction` (0, one atto, just below a half, a half, just above a half,
	## one atto below a whole), on and beside every integer range edge. Mode
	## 2 is a small whole number, `lo % 300`, with the same fractions.
	Input : { mode : U8, hi : U64, lo : U64, k : U8, delta : U8, fraction : U8, neg : Bool }

	generator : Fuzz.Generator(Input)
	generator = {
		mode: Fuzz.u8_in(0, 2),
		hi: Fuzz.u64,
		lo: Fuzz.u64,
		k: Fuzz.u8_in(0, 68),
		delta: Fuzz.u8_in(0, 4),
		fraction: Fuzz.u8_in(0, 5),
		neg: Fuzz.map(Fuzz.u8_in(0, 1), |b| b == 1),
	}.Fuzz

	valid : Input -> Bool
	valid = |input| input.mode <= 2 and input.k <= 68 and input.delta <= 4 and input.fraction <= 5

	fractions : List(U128)
	fractions = [0, 1, 499_999_999_999_999_999, 500_000_000_000_000_000, 500_000_000_000_000_001, 999_999_999_999_999_999]

	## The attos an input selects, as an I128 pattern.
	attos : Input -> Wide.Value
	attos = |input| {
		integer = match input.mode {
			1 => (1.U128).shl_wrap(input.k).plus_wrap(input.delta.to_u128()).minus_wrap(2)
			_ => (input.lo % 300).to_u128()
		}
		part = fractions.get(input.fraction.to_u64()) ?? 0
		mag = integer.times_wrap(scale).plus_wrap(part)
		pattern = match input.mode {
			0 => Wide.join(input.hi, input.lo)
			_ => Wide.pattern(Wide.value(input.neg, mag))
		}
		Wide.from_pattern(pattern, Wide.i128)
	}

	dec : Wide.Value -> Dec
	dec = |v| Dec.from_attos(Wide.to_i128(v))

	edge : Bool, U8, U8, U8 -> Input
	edge = |neg, k, delta, fraction| { mode: 1, hi: 0, lo: 0, k, delta, fraction, neg }

	small : Bool, U64, U8 -> Input
	small = |neg, n, fraction| { mode: 2, hi: 0, lo: n, k: 0, delta: 0, fraction, neg }

	raw : U64, U64 -> Input
	raw = |hi, lo| { mode: 0, hi, lo, k: 0, delta: 0, fraction: 0, neg: Bool.False }

	## Specials, halves, and both sides of every integer width's edges.
	examples : List(Fuzz.Example(Input))
	examples = {
		var $named = [
			("zero", small(Bool.False, 0, 0)),
			("one atto", small(Bool.False, 0, 1)),
			("minus one atto", small(Bool.True, 0, 1)),
			("half", small(Bool.False, 0, 3)),
			("minus half", small(Bool.True, 0, 3)),
			("just below a half", small(Bool.False, 0, 2)),
			("just above minus a half", small(Bool.True, 0, 2)),
			("minus one and a half", small(Bool.True, 1, 3)),
			("two and a half", small(Bool.False, 2, 3)),
			("almost one", small(Bool.False, 0, 5)),
			("almost minus one", small(Bool.True, 0, 5)),
			("Dec.highest", raw(0x7FFF_FFFF_FFFF_FFFF, U64.highest)),
			("Dec.lowest", raw(0x8000_0000_0000_0000, 0)),
		]
		for k in [7, 8, 15, 16, 31, 32, 63, 64] {
			label = "2^${k.to_str()}"
			$named = $named.concat([
				("below ${label}", edge(Bool.False, k, 1, 5)),
				(label, edge(Bool.False, k, 2, 0)),
				("half below ${label}", edge(Bool.False, k, 1, 3)),
				("-${label}", edge(Bool.True, k, 2, 0)),
				("beyond -${label}", edge(Bool.True, k, 2, 1)),
				("half beyond -${label}", edge(Bool.True, k, 2, 3)),
			])
		}
		$named.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input }))
	}

	Mode : [Trunc, Floor, Ceil, Round]

	whole : Wide.Value, Mode -> Wide.Value
	whole = |a, mode| {
		q = a.mag // scale
		r = a.mag % scale
		up = match mode {
			Trunc => Bool.False
			Floor => a.neg and r != 0
			Ceil => !a.neg and r != 0
			Round => r >= scale // 2
		}
		Wide.value(a.neg, if (up) q + 1 else q)
	}

	Kind : [Exact, Try, Wrap]

	Obs : { name : Str, kind : Kind, mode : Mode, dest : Wide.Type, got : Try(Wide.Value, [OutOfRange]) }

	exact : Str, Mode, Wide.Type, Wide.Value -> Obs
	exact = |name, mode, dest, v| { name, kind: Exact, mode, dest, got: Ok(v) }

	tried : Str, Mode, Wide.Type, Try(Wide.Value, [OutOfRange]) -> Obs
	tried = |name, mode, dest, got| { name, kind: Try, mode, dest, got }

	wrapped : Str, Wide.Type, Wide.Value -> Obs
	wrapped = |name, dest, v| { name, kind: Wrap, mode: Trunc, dest, got: Ok(v) }

	expected : Obs, Wide.Value -> Try(Wide.Value, [OutOfRange])
	expected = |o, a| {
		w = whole(a, o.mode)
		match o.kind {
			Exact => Ok(w)
			Wrap => Ok(Wide.wrap(w, o.dest))
			Try => if (Wide.fits(w, o.dest)) Ok(w) else Err(OutOfRange)
		}
	}

	show_try : Try(Wide.Value, [OutOfRange]) -> Str
	show_try = |t| match t {
		Ok(v) => "Ok(${Wide.show(v)})"
		Err(_) => "Err(OutOfRange)"
	}

	## The Dec as text, from its attos alone.
	show : Wide.Value -> Str
	show = |a| {
		digits = Wide.text(Wide.value(Bool.False, a.mag))
		padded = List.repeat('0', 19 - U64.min(19, digits.len())).concat(digits)
		cut = padded.len() - 18
		sign = if (a.neg) "-" else ""
		whole_text = Str.from_utf8(padded.take_first(cut)) ?? "?"
		fraction_text = Str.from_utf8(padded.drop_first(cut)) ?? "?"
		"${sign}${whole_text}.${fraction_text}"
	}

	goals : List(Obs) -> List(Str)
	goals = |obs| {
		per = obs.map(
			|o| match o.kind {
				Exact => [o.name]
				Try => ["${o.name} ok", "${o.name} out of range"]
				Wrap => ["${o.name} preserved", "${o.name} wrapped"]
			},
		)
		var $out = per.join().concat(["mutant:allocating conversion", "mutant:wrong direction"])
		if obs.any(|o| o.kind == Try) {
			$out = $out.concat(["mutant:try wraps", "mutant:edge rejected"])
		}
		if obs.any(|o| o.kind == Wrap) {
			$out = $out.append("mutant:wrap saturates")
		}
		if obs.any(|o| o.mode == Round) {
			$out = $out.append("mutant:ties to even")
		}
		$out
	}

	kill! : Str, Obs, Wide.Value, Try(Wide.Value, [OutOfRange]) => {}
	kill! = |goal, o, a, mutated| {
		if mutated != expected(o, a) {
			if mutated == o.got {
				crash "${goal} went undetected for Dec.${o.name}(${show(a)})"
			}
			Star.mark!(goal)
		}
	}

	check! : Wide.Value, List(Obs) => {}
	check! = |a, obs| {
		for o in obs {
			want = expected(o, a)
			if o.got != want {
				crash "Dec.${o.name}(${show(a)}): expected ${show_try(want)}, got ${show_try(o.got)}"
			}
			w = whole(a, o.mode)
			fits = Wide.fits(w, o.dest)
			match o.kind {
				Exact => Star.mark!(o.name)
				Try => Star.mark!(if (fits) "${o.name} ok" else "${o.name} out of range")
				Wrap => Star.mark!(if (fits) "${o.name} preserved" else "${o.name} wrapped")
			}
			other = match o.mode {
				Trunc => Round
				Floor => Ceil
				Ceil => Floor
				Round => Trunc
			}
			y = whole(a, other)
			if Wide.fits(y, o.dest) and y != w {
				kill!("mutant:wrong direction", o, a, Ok(if (o.kind == Wrap) Wide.wrap(y, o.dest) else y))
			}
			if o.kind == Try and !fits {
				kill!("mutant:try wraps", o, a, Ok(Wide.wrap(w, o.dest)))
			}
			if o.kind == Try and fits and (w == Wide.max(o.dest) or w == Wide.min(o.dest)) {
				kill!("mutant:edge rejected", o, a, Err(OutOfRange))
			}
			if o.kind == Wrap and !fits {
				kill!("mutant:wrap saturates", o, a, Ok(Wide.saturate(w, o.dest)))
			}
			if o.mode == Round and a.mag % scale == scale // 2 {
				# Ties to even instead of away from zero.
				q = a.mag // scale
				even = Wide.value(a.neg, if (q % 2 == 0) q else q + 1)
				if Wide.fits(even, o.dest) {
					kill!("mutant:ties to even", o, a, Ok(even))
				}
			}
		}
	}
}
