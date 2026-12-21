app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import ParseFloat
import numFromStrPrefix/FloatOracle as FloatOracle

target = ParseFloat.suite(
	"strToF64",
	FloatOracle.f64,
	F64.from_str,
	F64.to_bits,
	[
		("seed exponent", "-1.7976931348623157e308", Ok(0xffefffffffffffff)),
		("minimum subnormal", "4.9406564584124654e-324", Ok(0x1)),
		("half the minimum subnormal", "0x1p-1075", Ok(0x0)),
		("minimum normal", "0x1p-1022", Ok(0x10000000000000)),
		("maximum finite", "1.7976931348623157e308", Ok(0x7fefffffffffffff)),
		("overflow", "1e+309", Err(BadNumStr)),
		("tie rounds down", "9007199254740993", Ok(0x4340000000000000)),
		("tie rounds up", "9007199254740995", Ok(0x4340000000000002)),
		("tie plus a distant bit", "1.00000000000000011102230246251565404236316680908203125000000001", Ok(0x3ff0000000000001)),
	],
)
