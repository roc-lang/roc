app [
	main!,
	provide_align_i128,
	provide_compact_stack,
	provide_spill_float_hfa,
	provide_spill_i128,
	provide_spill_integer_pair,
	provide_zero_sized_wrapper,
] { pf: platform "./main.roc" }

import pf.Probe exposing [LayoutProbe]

# An optimized build leaves out inline `expect`s, so a failed check crashes.
require! : Bool, Str => {}
require! = |ok, message| if (ok) {} else {
	crash message
}

main! = || {
	zero_sized_wrapper_back = Probe.roundtrip_zero_sized_wrapper!(Marker, { empty: {}, only: 6.5 })
	require!(zero_sized_wrapper_back.only == 7.5, "hosted zero sized wrapper mismatch")

	nested_hfa = { wrapped: FloatOnly(12.5), raw: -7.25 }
	nested_hfa_back = Probe.spill_float_hfa!(0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, nested_hfa)
	require!(
		match nested_hfa_back.wrapped {
			FloatOnly(number) => number == 12.5 and nested_hfa_back.raw == -7.25
		},
		"hosted nested hfa mismatch",
	)

	integer_pair = { first: -0x102030405060708, second: 0x8877665544332211 }
	integer_pair_back = Probe.spill_integer_pair!(1, 2, 3, 4, 5, 6, 7, integer_pair)
	require!(integer_pair_back.first == integer_pair.first and integer_pair_back.second == integer_pair.second, "hosted integer pair mismatch")

	wide_i128 : I128
	wide_i128 = 0x00112233445566778899AABBCCDDEEFF
	aligned_i128 = Probe.align_i128!(9, wide_i128)
	require!(aligned_i128 == wide_i128, "hosted aligned i128 mismatch")
	spilled_i128 = Probe.spill_i128!(1, 2, 3, 4, 5, wide_i128)
	require!(spilled_i128 == wide_i128, "hosted spilled i128 mismatch")
	compact_stack = Probe.compact_stack!(1, 2, 3, 4, 5, 6, 7, 8, 0x12, 0x3456, 0x789ABCDE)
	require!(compact_stack == 0x12 + 0x3456 + 0x789ABCDE, "hosted compact stack mismatch")

	wide = Wide({
		label: "layout-wide",
		a: Box.box(1),
		b: Box.box(2),
		c: Box.box(3),
		d: Box.box(4),
		e: Box.box(5),
		f: Box.box(6),
		g: Box.box(7),
		h: Box.box(8),
	})
	wide_back = Probe.roundtrip!(wide)
	require!(
		match wide_back {
			Wide(payload) => payload.label == "layout-wide"
			_ => False
		},
		"hosted wide mismatch",
	)

	aligned_back = Probe.roundtrip!(Aligned({ marker: 99, token: Box.box(123), flag: 7, tiny: 3 }))
	require!(
		match aligned_back {
			Aligned(payload) => payload.marker == 99 and payload.flag == 7 and payload.tiny == 3
			_ => False
		},
		"hosted aligned mismatch",
	)

	empty_back = Probe.roundtrip!(Empty)
	require!(
		match empty_back {
			Empty => True
			_ => False
		},
		"hosted empty mismatch",
	)

	{}
}

provide_zero_sized_wrapper = |_, value| { empty: {}, only: value.only + 1.0 }

provide_spill_float_hfa = |_, _, _, _, _, _, _, value| value

provide_spill_integer_pair = |_, _, _, _, _, _, _, value| value

provide_align_i128 = |_, value| value

provide_spill_i128 = |_, _, _, _, _, value| value

provide_compact_stack = |_, _, _, _, _, _, _, _, tiny, short, word| {
	tiny.to_u64() + short.to_u64() + word.to_u64()
}
