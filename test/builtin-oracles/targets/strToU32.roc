app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import WholeNumber

target = WholeNumber.integer(
	"strToU32",
	4294967295,
	0,
	"4294967296",
	"-1",
	U32.from_str,
	U32.to_str,
)
