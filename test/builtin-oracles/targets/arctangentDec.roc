app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import OraclePolicy

# Compose integer generators into a full-width Dec, then vary its magnitude.
# Every signed 128-bit payload is reachable (with shift = 0); larger shifts
# also exercise tiny values instead of concentrating near Dec's limits.
decimal : Fuzz.Generator(Dec)
decimal = Fuzz.map(
	{ high: Fuzz.u64, low: Fuzz.u64, shift: Fuzz.u8_in(0, 127) }.Fuzz,
	|{ high, low, shift }| {
		bits = high.to_u128().shl_wrap(64).bitwise_or(low.to_u128())
		Dec.from_attos(bits.to_i128_wrap().shr_wrap(shift))
	},
)

Input : { x : Dec, y : Dec }

Observation : { angle : Dec, unary : Dec }

Verdict : [Correct, WrongAxis, WrongSign, WrongUnary, WrongAngle]

# Allow twice the 64-atto error of atan2 for comparisons between two
# approximations. The floating comparisons include binary64 conversion.
tolerance : Dec
tolerance = 0.000000000000000128

check : Input, Observation -> Verdict
check = |{ x, y }, { angle, unary }| {
	if angle.abs() > Dec.pi + tolerance {
		return WrongAngle
	}
	if unary.abs() > Dec.pi / 2 + tolerance {
		return WrongUnary
	}
	if y == 0 {
		expected = if (x < 0) 3.141592653589793238 else 0
		if angle != expected or unary != 0 {
			return WrongAxis
		}
	} else if x == 0 {
		expected = if (y > 0) 1.570796326794896619 else -1.570796326794896619
		if angle != expected {
			return WrongAxis
		}
	}
	if (y > 0 and angle < -tolerance) or (y < 0 and angle > tolerance) {
		return WrongSign
	}

	# Alternating series for atan(1/2), with pi from Machin's formula.
	# These decimal answers distinguish errors too small to see in binary64.
	if x == -1 and y == 0.5 {
		if (unary - 0.463647609000806116).abs() > 0.000000000000000064 {
			return WrongUnary
		}
		if (angle - 2.677945044588987122).abs() > 0.000000000000000064 {
			return WrongAngle
		}
	}
	reference = F64.atan2({ x: x.to_f64(), y: y.to_f64() })
	if (angle.to_f64() - reference).abs() > 4e-15 {
		return WrongAngle
	}
	if (unary.to_f64() - F64.atan(y.to_f64())).abs() > 4e-15 {
		return WrongUnary
	}
	Correct
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ x, y } = input
	# Both operations return inline scalars, so no heap storage is needed.
	{ value: actual, stats } = Star.measure!(
		"atan",
		|| {
			angle: Dec.atan2({ x, y }),
			unary: Dec.atan(y),
		},
	)
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in Dec atan/atan2"
	}
	{ angle, unary } = actual
	verdict = check(input, actual)
	if verdict != Correct {
		crash "Dec arctangent ${Str.inspect(verdict)} for ${Str.inspect({ x, y, actual })}"
	}
	if (unary - Dec.atan2({ x: 1, y })).abs() > tolerance {
		crash "Dec atan and atan2(1,y) disagree"
	}
	# Dec.lowest cannot be negated. All other checks include it.
	if y != Dec.lowest and y != 0 {
		if (angle + Dec.atan2({ x, y: -y })).abs() > tolerance {
			crash "Dec.atan2 must be approximately odd in y"
		}
		if (unary + Dec.atan(-y)).abs() > tolerance {
			crash "Dec.atan must be approximately odd"
		}
	}

	if x == 0 and y == 0 {
		Star.mark!("origin")
	}
	if x == -1 and y == 0 {
		Star.mark!("negative x axis")
		if check(input, { ..actual, angle: -Dec.pi }) != WrongAxis {
			crash "accepted negative pi on the branch cut"
		}
		Star.mark!("mutant:negative-pi")
	}
	if x == 0 and y == -1 {
		Star.mark!("vertical axis")
	}
	if x == -1 and y == 0.5 {
		Star.mark!("finite vector")
		if check(input, { ..actual, angle: unary }) != WrongAngle {
			crash "accepted missing quadrant correction"
		}
		Star.mark!("mutant:ignore-negative-x")
		if check(input, { ..actual, unary: 0.463647609000806 }) != WrongUnary {
			crash "accepted atan truncated to 15 decimals"
		}
		Star.mark!("mutant:truncate-atan")
	}
	if x == Dec.highest and y == Dec.lowest {
		Star.mark!("full range")
		if check(input, { ..actual, angle: -angle }) != WrongSign {
			crash "accepted wrong half-plane"
		}
		Star.mark!("mutant:lose-y-sign")
	}
	if x == 0.5 and y == -3 {
		Star.mark!("steep vector")
		if check(input, { ..actual, angle: Dec.pi / 2 - Dec.atan(x / y) }) != WrongSign {
			crash "accepted a steep vector in the wrong half-plane"
		}
		Star.mark!("mutant:steep-half-plane")
	}
	if x == 1 and y == 0.001 {
		Star.mark!("small argument")
		if check(input, { ..actual, unary: y }) != WrongUnary {
			crash "accepted atan(y) = y for a small argument"
		}
		Star.mark!("mutant:linear-small-atan")
	}
	if x.to_attos() == 1 and y.to_attos() == 1 {
		if (angle - 0.785398163397448310).abs() > 0.000000000000000064 {
			crash "one-atto diagonal did not give pi/4"
		}
		Star.mark!("one atto diagonal")
	}
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "origin", revision: "1", make: || { x: 0, y: 0 } }),
		Fuzz.example({ name: "negative-axis", revision: "1", make: || { x: -1, y: 0 } }),
		Fuzz.example({ name: "vertical-axis", revision: "1", make: || { x: 0, y: -1 } }),
		Fuzz.example({ name: "finite-vector", revision: "1", make: || { x: -1, y: 0.5 } }),
		Fuzz.example({ name: "full-range", revision: "1", make: || { x: Dec.highest, y: Dec.lowest } }),
		Fuzz.example({ name: "one-atto-diagonal", revision: "1", make: || { x: Dec.from_attos(1), y: Dec.from_attos(1) } }),
		Fuzz.example({ name: "steep-vector", revision: "1", make: || { x: 0.5, y: -3 } }),
		Fuzz.example({ name: "small-argument", revision: "1", make: || { x: 1, y: 0.001 } }),
	],
	name: "arctangentDec",
	generator: { x: decimal, y: decimal }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals([
	"origin",
	"negative x axis",
	"vertical axis",
	"finite vector",
	"full range",
	"one atto diagonal",
	"mutant:negative-pi",
	"mutant:ignore-negative-x",
	"mutant:truncate-atan",
	"mutant:lose-y-sign",
	"steep vector",
	"small argument",
	"mutant:steep-half-plane",
	"mutant:linear-small-atan",
])
