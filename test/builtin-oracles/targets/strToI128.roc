app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToI128",
	170141183460469231731687303715884105727,
	170141183460469231731687303715884105728,
	"170141183460469231731687303715884105728",
	"-170141183460469231731687303715884105729",
	I128.from_str,
	I128.to_str,
)
