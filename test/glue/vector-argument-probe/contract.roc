app [
	main!,
	provide_u8x16,
	provide_i8x16,
	provide_u16x8,
	provide_i16x8,
	provide_u32x4,
	provide_i32x4,
	provide_u64x2,
	provide_i64x2,
	provide_exhaust_registers,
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
	i8x16 = I8x16.from_u128_bits(bits_b)
	u16x8 = U16x8.from_u128_bits(bits_b)
	i16x8 = I16x8.from_u128_bits(bits_a)
	u32x4 = U32x4.from_u128_bits(bits_a)
	i32x4 = I32x4.from_u128_bits(bits_b)
	u64x2 = U64x2.from_u128_bits(bits_b)
	i64x2 = I64x2.from_u128_bits(bits_a)

	u8x16_back = Probe.roundtrip_u8x16!(u8x16)
	i8x16_back = Probe.roundtrip_i8x16!(i8x16)
	u16x8_back = Probe.roundtrip_u16x8!(u16x8)
	i16x8_back = Probe.roundtrip_i16x8!(i16x8)
	u32x4_back = Probe.roundtrip_u32x4!(u32x4)
	i32x4_back = Probe.roundtrip_i32x4!(i32x4)
	u64x2_back = Probe.roundtrip_u64x2!(u64x2)
	i64x2_back = Probe.roundtrip_i64x2!(i64x2)
	require!(u8x16_back.to_u128_bits() == bits_a, "hosted u8x16 mismatch")
	require!(i8x16_back.to_u128_bits() == bits_b, "hosted i8x16 mismatch")
	require!(u16x8_back.to_u128_bits() == bits_b, "hosted u16x8 mismatch")
	require!(i16x8_back.to_u128_bits() == bits_a, "hosted i16x8 mismatch")
	require!(u32x4_back.to_u128_bits() == bits_a, "hosted u32x4 mismatch")
	require!(i32x4_back.to_u128_bits() == bits_b, "hosted i32x4 mismatch")
	require!(u64x2_back.to_u128_bits() == bits_b, "hosted u64x2 mismatch")
	require!(i64x2_back.to_u128_bits() == bits_a, "hosted i64x2 mismatch")

	exhausted = Probe.exhaust_registers!(1, 2, 3, 4, 5, 6, 0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, u8x16)
	require!(exhausted.to_u128_bits() == bits_a, "hosted exhausted mismatch")

	{}
}

provide_u8x16 = |value| value

provide_i8x16 = |value| value

provide_u16x8 = |value| value

provide_i16x8 = |value| value

provide_u32x4 = |value| value

provide_i32x4 = |value| value

provide_u64x2 = |value| value

provide_i64x2 = |value| value

provide_exhaust_registers = |_, _, _, _, _, _, _, _, _, _, _, _, _, _, value| value
