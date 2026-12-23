app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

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
