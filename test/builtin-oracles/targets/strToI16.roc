app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToI16",
	32767,
	32768,
	"32768",
	"-32769",
	I16.from_str,
	I16.to_str,
)
