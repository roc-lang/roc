app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import FloatAtan
import OraclePolicy

# Compose two typed float generators; both include arbitrary bits and IEEE edges.
Input : { x : F32, y : F32 }

test! : Input => Fuzz.Outcome
test! = |{ x, y }| {
	# Scalar arithmetic needs no heap storage. Keep the reference,
	# diagnostics and mutation checks outside the measured region.
	{ value: { unary, angle }, stats } = Star.measure!(
		"atan",
		|| {
			unary: F32.atan(y),
			angle: F32.atan2({ x, y }),
		},
	)
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in F32 atan/atan2"
	}
	FloatAtan.verify!(Single, x.to_f64(), y.to_f64(), { unary: unary.to_f64(), angle: angle.to_f64() })
	if !y.is_nan() and unary.to_bits() != F32.atan(y.negate()).negate().to_bits() {
		crash "atan must be odd, including signed zero"
	}
	if !x.is_nan() and !y.is_nan() and angle.to_bits() != F32.atan2({ x, y: y.negate() }).negate().to_bits() {
		crash "atan2 must be odd in y"
	}
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "positive-zero-origin", revision: "1", make: || { x: 0, y: 0 } }),
		Fuzz.example({ name: "finite-vector", revision: "1", make: || { x: -1, y: 0.5 } }),
		Fuzz.example({ name: "negative-zero-branch", revision: "1", make: || { x: F32.from_bits(0x80000000), y: F32.from_bits(0x80000000) } }),
		Fuzz.example({ name: "negative-zero-result", revision: "1", make: || { x: 0, y: F32.from_bits(0x80000000) } }),
		Fuzz.example({ name: "vertical-axis", revision: "1", make: || { x: 0, y: -1 } }),
		Fuzz.example({ name: "infinite-diagonal", revision: "1", make: || { x: -F32.infinity, y: F32.infinity } }),
		Fuzz.example({ name: "infinite-x", revision: "1", make: || { x: F32.infinity, y: -1 } }),
		Fuzz.example({ name: "infinite-y", revision: "1", make: || { x: 1, y: -F32.infinity } }),
		Fuzz.example({ name: "nan-x", revision: "1", make: || { x: F32.nan, y: 1 } }),
		Fuzz.example({ name: "nan-y", revision: "1", make: || { x: 1, y: F32.nan } }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || { x: 1, y: F32.from_bits(1) } }),
		Fuzz.example({ name: "negative-axis-below", revision: "1", make: || { x: -1, y: F32.from_bits(0x80000000) } }),
		Fuzz.example({ name: "steep-vector", revision: "1", make: || { x: 0.5, y: -3 } }),
		Fuzz.example({ name: "small-argument", revision: "1", make: || { x: 1, y: FloatAtan.small_y(Single).to_f32_wrap() } }),
	],
	name: "arctangentF32",
	generator: { x: Fuzz.f32, y: Fuzz.f32 }.Fuzz,
	test!,
	show: |{ x, y }| Str.inspect({ x, y, x_bits: x.to_bits(), y_bits: y.to_bits(), angle_bits: F32.atan2({ x, y }).to_bits(), reference_bits: F64.atan2({ x: x.to_f64(), y: y.to_f64() }).to_f32_wrap().to_bits() }),
}).with_goals(FloatAtan.goals)
