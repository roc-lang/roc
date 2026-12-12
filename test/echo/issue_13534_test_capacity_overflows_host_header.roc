# An `expect` asking for a string capacity of `U64.highest - 8` bytes leaves
# room for the string's refcount but none for the header `roc test`'s host adds
# to the block, so the host cannot satisfy the allocation and the test fails.
huge = |extra| Str.with_capacity(U64.highest - 8 + extra)

expect huge(0).is_empty()
