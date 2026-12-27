app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToI64",
	9223372036854775807,
	9223372036854775808,
	"9223372036854775808",
	"-9223372036854775809",
	I64.from_str,
	I64.to_str,
)
