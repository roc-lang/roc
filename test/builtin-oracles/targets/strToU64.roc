app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToU64",
	18446744073709551615,
	0,
	"18446744073709551616",
	"-1",
	U64.from_str,
	U64.to_str,
)
