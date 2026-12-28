app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToU128",
	340282366920938463463374607431768211455,
	0,
	"340282366920938463463374607431768211456",
	"-1",
	U128.from_str,
	U128.to_str,
)
