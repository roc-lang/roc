app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToI32",
	2147483647,
	2147483648,
	"2147483648",
	"-2147483649",
	I32.from_str,
	I32.to_str,
)
