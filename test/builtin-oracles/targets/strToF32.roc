app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import ParseFloat
import numFromStrPrefix/FloatOracle as FloatOracle

target = ParseFloat.suite(
	"strToF32",
	FloatOracle.f32,
	F32.from_str,
	|value| value.to_bits().to_u64(),
	[
		("seed exponent", "1.25e-10", Ok(0x2f09705f)),
		("minimum subnormal", "1.401298464324817e-45", Ok(0x1)),
		("half the minimum subnormal", "0x1p-150", Ok(0x0)),
		("minimum normal", "0x1p-126", Ok(0x800000)),
		("maximum finite", "3.4028234663852886e38", Ok(0x7f7fffff)),
		("overflow", "1e+39", Err(BadNumStr)),
		("tie rounds down", "16777217", Ok(0x4b800000)),
		("tie rounds up", "16777219", Ok(0x4b800002)),
		("tie plus a distant bit", "1.00000005960464477539062500000000000001", Ok(0x3f800001)),
	],
)
