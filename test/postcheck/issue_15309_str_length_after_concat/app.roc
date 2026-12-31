app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/15309
# `grow` adds to `s` and then reads the length `s` had before the addition.
# The length does not depend on the string's bytes staying alive, so the
# addition extends the string in place and `n` rounds allocate a number of
# times that grows less than linearly in `n`.
grow : Str, U64, U64 -> (Str, U64)
grow = |s, total, k| if k == 0 (s, total) else {
	longer = s.concat("xy")
	grow(longer, total + s.count_utf8_bytes(), k - 1)
}

# The rounds read lengths 0, 2, 4, ..., 2(n - 1), which total n(n - 1), and
# the final string is 2n bytes long.
probe : U64 -> U64
probe = |n| {
	(s, total) = grow("", 0, n)
	total + s.count_utf8_bytes()
}
