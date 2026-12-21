app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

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
