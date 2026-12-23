app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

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
