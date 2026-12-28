# An `expect` asking for a string capacity of 2^62 bytes, within the largest
# string Roc allows but beyond any machine's address space, so `roc test`'s
# host cannot satisfy the allocation and the test fails as out of memory.
huge = |extra| Str.with_capacity(4611686018427387904 + extra)

expect huge(0).is_empty()
