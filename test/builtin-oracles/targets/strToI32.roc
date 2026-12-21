app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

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
