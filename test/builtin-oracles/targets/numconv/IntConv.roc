import pf.Fuzz
import pf.Star
import Wide

## Integer-to-integer conversions, checked against the exact `Wide` model:
## a widening conversion returns the value, a `_try` conversion returns it
## exactly when the destination holds it, and a `_wrap` conversion returns
## the low bits of its two's complement pattern.
IntConv :: {}.{

	## `mode` 0 reads `hi`/`lo` as a raw pattern, 1 picks a small value, and
	## 2 picks `±(2^k + delta - 2)`, which lands on and next to every range
	## edge of every width.
	Input : { mode : U8, hi : U64, lo : U64, k : U8, delta : U8, neg : Bool }

	generator : Fuzz.Generator(Input)
	generator = {
		mode: Fuzz.u8_in(0, 2),
		hi: Fuzz.u64,
		lo: Fuzz.u64,
		k: Fuzz.u8_in(0, 128),
		delta: Fuzz.u8_in(0, 4),
		neg: Fuzz.map(Fuzz.u8_in(0, 1), |b| b == 1),
	}.Fuzz

	valid : Input -> Bool
	valid = |input| input.mode <= 2 and input.k <= 128 and input.delta <= 4

	## The magnitude `2^k + delta - 2` of an edge input, modulo 2^128.
	edge_magnitude : Input -> U128
	edge_magnitude = |input| {
		base = if (input.k >= 128) 0.U128 else (1.U128).shl_wrap(input.k)
		base.plus_wrap(Wide.join(0, u64_of(input.delta))).minus_wrap(2)
	}

	pattern_of : Input -> U128
	pattern_of = |input| match input.mode {
		0 => Wide.join(input.hi, input.lo)
		1 => Wide.pattern(Wide.value(input.neg, Wide.join(0, input.lo % 300)))
		_ => Wide.pattern(Wide.value(input.neg, edge_magnitude(input)))
	}

	## Whether an edge input denotes its exact value, below 2^128.
	exact_edge : Input -> Bool
	exact_edge = |input| input.mode != 2 or input.k < 128 or input.delta < 2

	u64_of : U8 -> U64
	u64_of = |byte| {
		var $out = 0.U64
		for k in (0.U8).until(8) {
			if byte.shr_zf_wrap(k).bitwise_and(1) == 1 {
				$out = $out.bitwise_or((1.U64).shl_wrap(k))
			}
		}
		$out
	}

	## The value of the source type that an input selects.
	source : Input, Wide.Type -> Wide.Value
	source = |input, t| Wide.from_pattern(pattern_of(input), t)

	## `delta` 1, 2 and 3 select one below, exactly, and one above `2^k`.
	edge : Bool, U8, U8 -> Input
	edge = |neg, k, delta| { mode: 2, hi: 0, lo: 0, k, delta, neg }

	smallest : Bool, U64 -> Input
	smallest = |neg, n| { mode: 1, hi: 0, lo: n, k: 0, delta: 0, neg }

	## Inputs on and beside every destination range edge the source can hold.
	examples : Wide.Type, List(Obs) -> List(Fuzz.Example(Input))
	examples = |src, obs| {
		var $named = [
			("zero", smallest(Bool.False, 0)),
			("one", smallest(Bool.False, 1)),
			("minus one", smallest(Bool.True, 1)),
			("source maximum", edge(Bool.False, if (src.signed) src.width - 1 else src.width, 1)),
			("source minimum", if (src.signed) edge(Bool.True, src.width - 1, 2) else smallest(Bool.False, 0)),
		]
		for t in Wide.types {
			if obs.any(|o| o.dest.name == t.name) {
				w = if (t.signed) t.width - 1 else t.width
				$named = $named.concat([
					("${t.name} maximum", edge(Bool.False, w, 1)),
					("${t.name} maximum + 1", edge(Bool.False, w, 2)),
					("${t.name} minimum - 1", if (t.signed) edge(Bool.True, w, 3) else smallest(Bool.True, 1)),
					("${t.name} minimum", if (t.signed) edge(Bool.True, w, 2) else smallest(Bool.False, 0)),
				])
			}
		}
		var $seen = []
		var $out = []
		for (name, input) in $named {
			v = source(input, src)
			intended = if (input.mode == 2) Wide.value(input.neg, edge_magnitude(input)) else v
			# Keep an edge only if the source holds it exactly.
			if exact_edge(input) and Wide.fits(intended, src) and !$seen.contains(v) {
				$seen = $seen.append(v)
				$out = $out.append(Fuzz.example({ name, revision: "1", make: || input }))
			}
		}
		$out
	}

	Kind : [Exact, Try, Wrap]

	## One conversion result, decoded into the model.
	Obs : { name : Str, kind : Kind, dest : Wide.Type, got : Try(Wide.Value, [OutOfRange]) }

	exact : Str, Wide.Type, Wide.Value -> Obs
	exact = |name, dest, v| { name, kind: Exact, dest, got: Ok(v) }

	tried : Str, Wide.Type, Try(Wide.Value, [OutOfRange]) -> Obs
	tried = |name, dest, got| { name, kind: Try, dest, got }

	wrapped : Str, Wide.Type, Wide.Value -> Obs
	wrapped = |name, dest, v| { name, kind: Wrap, dest, got: Ok(v) }

	expected : Kind, Wide.Value, Wide.Type -> Try(Wide.Value, [OutOfRange])
	expected = |kind, v, dest| match kind {
		Exact => Ok(v)
		Wrap => Ok(Wide.wrap(v, dest))
		Try => if (Wide.fits(v, dest)) Ok(v) else Err(OutOfRange)
	}

	Verdict : [Correct, WrongValue, MissedRange, SpuriousRange]

	judge : Kind, Wide.Value, Wide.Type, Try(Wide.Value, [OutOfRange]) -> Verdict
	judge = |kind, v, dest, got| match (expected(kind, v, dest), got) {
		(Ok(a), Ok(b)) => if (a == b) Correct else WrongValue
		(Err(_), Err(_)) => Correct
		(Err(_), Ok(_)) => MissedRange
		(Ok(_), Err(_)) => SpuriousRange
	}

	can_leave : Wide.Type, Wide.Type -> Bool
	can_leave = |src, dest| !Wide.contains(dest, src)

	## Coverage goals for one source type's conversions.
	goals : Wide.Type, List(Obs) -> List(Str)
	goals = |src, obs| {
		var $out = ["mutant:allocating conversion"]
		for o in obs {
			$out = $out.concat(
				match o.kind {
					Exact => [o.name]
					Try => if (can_leave(src, o.dest)) ["${o.name} ok", "${o.name} out of range"] else ["${o.name} ok"]
					Wrap => if (can_leave(src, o.dest)) ["${o.name} preserved", "${o.name} wrapped"] else ["${o.name} preserved"]
				},
			)
		}
		if obs.any(|o| o.kind == Try) {
			$out = $out.append("mutant:edge rejected")
		}
		if obs.any(|o| o.kind == Try and can_leave(src, o.dest)) {
			$out = $out.concat(["mutant:try wraps", "mutant:try saturates"])
		}
		if obs.any(|o| o.kind == Wrap and can_leave(src, o.dest)) {
			$out = $out.append("mutant:wrap saturates")
		}
		if obs.any(|o| o.kind != Try and o.dest.width > src.width) {
			$out = $out.append(if (src.signed) "mutant:zero extension" else "mutant:sign extension")
		}
		$out
	}

	## Require the oracle to reject a defective result wherever it differs
	## from the reference.
	kill! : Str, Obs, Wide.Value, Try(Wide.Value, [OutOfRange]) => {}
	kill! = |goal, o, v, mutated| {
		if mutated != expected(o.kind, v, o.dest) {
			if judge(o.kind, v, o.dest, mutated) == Correct {
				crash "${goal} went undetected for ${o.name}(${Wide.show(v)})"
			}
			Star.mark!(goal)
		}
	}

	show_try : Try(Wide.Value, [OutOfRange]) -> Str
	show_try = |t| match t {
		Ok(v) => "Ok(${Wide.show(v)})"
		Err(_) => "Err(OutOfRange)"
	}

	check! : Wide.Type, Wide.Value, List(Obs) => {}
	check! = |src, v, obs| {
		for o in obs {
			verdict = judge(o.kind, v, o.dest, o.got)
			if verdict != Correct {
				crash "${src.name}.${o.name}(${Wide.show(v)}): ${Str.inspect(verdict)}, expected ${show_try(expected(o.kind, v, o.dest))}, got ${show_try(o.got)}"
			}
			fits = Wide.fits(v, o.dest)
			match o.kind {
				Exact => Star.mark!(o.name)
				Try => Star.mark!(if (fits) "${o.name} ok" else "${o.name} out of range")
				Wrap => Star.mark!(if (fits) "${o.name} preserved" else "${o.name} wrapped")
			}
			if o.kind == Try {
				if fits and (v == Wide.max(o.dest) or v == Wide.min(o.dest)) {
					kill!("mutant:edge rejected", o, v, Err(OutOfRange))
				}
				if !fits {
					kill!("mutant:try wraps", o, v, Ok(Wide.wrap(v, o.dest)))
					kill!("mutant:try saturates", o, v, Ok(Wide.saturate(v, o.dest)))
				}
			} else {
				if !fits {
					kill!("mutant:wrap saturates", o, v, Ok(Wide.saturate(v, o.dest)))
				}
				if o.dest.width > src.width {
					# Extend the source pattern with the wrong kind of bits.
					low = Wide.pattern(v).bitwise_and(Wide.mask(src.width))
					flipped = { name: src.name, width: src.width, signed: !src.signed }
					extended = if (src.signed) low else Wide.pattern(Wide.from_pattern(low, flipped))
					kill!(if (src.signed) "mutant:zero extension" else "mutant:sign extension", o, v, Ok(Wide.from_pattern(extended, o.dest)))
				}
			}
		}
	}

	show : Wide.Type -> (Input -> Str)
	show = |src| |input| "${Str.inspect(input)} = ${Wide.show(source(input, src))}"
}
