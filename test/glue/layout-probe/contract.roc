app [
	main!,
	provide_vector_record,
	provide_vector_quad,
	provide_vector_hva,
	provide_vector_wrapper,
	provide_vector_tuple,
	provide_vector_tag,
	make_vector_tag,
	provide_spill_vector_hva,
] { pf: platform "./main.roc" }

import pf.Probe

# An optimized build leaves out inline `expect`s, so a failed check crashes.
require! : Bool, Str => {}
require! = |ok, message| if (ok) {} else {
	crash message
}

main! = || {
	bits_a = 0x00112233445566778899AABBCCDDEEFF
	bits_b = 0xFFEEDDCCBBAA99887766554433221100

	u8x16 = U8x16.from_u128_bits(bits_a)
	i16x8 = I16x8.from_u128_bits(bits_a)
	u32x4 = U32x4.from_u128_bits(bits_a)
	i32x4 = I32x4.from_u128_bits(bits_b)
	i64x2 = I64x2.from_u128_bits(bits_a)

	vector_record = { before: 0x1020304050607080, bytes: u8x16, words: i32x4, after: 0xA0B0C0D0 }
	vector_record_back = Probe.roundtrip_vector_record!(vector_record)
	require!(vector_record_back.before == vector_record.before, "hosted vector record mismatch")
	require!(vector_record_back.bytes.to_u128_bits() == bits_a, "hosted vector record mismatch")
	require!(vector_record_back.words.to_u128_bits() == bits_b, "hosted vector record mismatch")
	require!(vector_record_back.after == vector_record.after, "hosted vector record mismatch")

	vector_quad = { a: u8x16, b: i16x8, c: u32x4, d: i64x2 }
	vector_quad_back = Probe.roundtrip_vector_quad!(vector_quad)
	require!(vector_quad_back.a.to_u128_bits() == bits_a, "hosted vector quad mismatch")
	require!(vector_quad_back.b.to_u128_bits() == bits_a, "hosted vector quad mismatch")
	require!(vector_quad_back.c.to_u128_bits() == bits_a, "hosted vector quad mismatch")
	require!(vector_quad_back.d.to_u128_bits() == bits_a, "hosted vector quad mismatch")

	vector_hva = { a: u8x16, b: u8x16, c: u8x16, d: u8x16 }
	vector_hva_back = Probe.roundtrip_vector_hva!(vector_hva)
	require!(vector_hva_back.a.to_u128_bits() == bits_a, "hosted vector hva mismatch")
	require!(vector_hva_back.b.to_u128_bits() == bits_a, "hosted vector hva mismatch")
	require!(vector_hva_back.c.to_u128_bits() == bits_a, "hosted vector hva mismatch")
	require!(vector_hva_back.d.to_u128_bits() == bits_a, "hosted vector hva mismatch")

	vector_wrapper = { only: u8x16 }
	vector_wrapper_back = Probe.roundtrip_vector_wrapper!(vector_wrapper)
	require!(vector_wrapper_back.only.to_u128_bits() == bits_a, "hosted vector wrapper mismatch")

	vector_tuple = (0x1020304050607080.U64, u8x16, i16x8)
	vector_tuple_back = Probe.roundtrip_vector_tuple!(vector_tuple)
	require!(vector_tuple_back.0 == vector_tuple.0, "hosted vector tuple mismatch")
	require!(vector_tuple_back.1.to_u128_bits() == bits_a, "hosted vector tuple mismatch")
	require!(vector_tuple_back.2.to_u128_bits() == bits_a, "hosted vector tuple mismatch")

	vector_tag = Pair(0x1020304050607080, i16x8)
	vector_tag_back = Probe.roundtrip_vector_tag!(vector_tag)
	require!(
		match vector_tag_back {
			Pair(number, vector) => number == 0x1020304050607080 and vector.to_u128_bits() == bits_a
			_ => False
		},
		"hosted vector tag mismatch",
	)

	nested_hva = { wrapped: VectorOnly(u8x16), raw: U8x16.from_u128_bits(bits_b) }
	nested_hva_back = Probe.spill_vector_hva!(u8x16, u8x16, u8x16, u8x16, u8x16, u8x16, u8x16, nested_hva)
	require!(
		match nested_hva_back.wrapped {
			VectorOnly(vector) => vector.to_u128_bits() == bits_a and nested_hva_back.raw.to_u128_bits() == bits_b
		},
		"hosted nested hva mismatch",
	)

	{}
}

provide_vector_record = |value| value

provide_vector_quad = |value| value

provide_vector_hva = |value| value

provide_vector_wrapper = |value| value

provide_vector_tuple = |value| value

provide_vector_tag = |value| value

make_vector_tag = |_| Pair(0x1020304050607080, I16x8.from_u128_bits(0x00112233445566778899AABBCCDDEEFF))

provide_spill_vector_hva = |_, _, _, _, _, _, _, value| value
