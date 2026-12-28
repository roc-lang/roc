# https://github.com/roc-lang/roc/issues/12886
#
# Under --specialize=no, an erased step that returns a call of a generic
# top-level procedure hands its allocation to that procedure's reuse variant.
# The variant calls itself, and reads the type table its caller built, so the
# table must have the variant's layout. Each value's descriptor comes from
# that table, so a wrong layout reads a wrong descriptor.
Issue12886ReuseVariantTable := {}

wrap : a, U64 -> (() -> a)
wrap = |x, n| if n == 0 (|| x) else wrap(x, n - 1)

make : a -> (() -> (() -> a))
make = |item| || wrap(item, 3)

wrap_pair : a, b, U64 -> (() -> (a, b))
wrap_pair = |x, y, n| if n == 0 (|| (x, y)) else wrap_pair(x, y, n - 1)

make_pair : a, b -> (() -> (() -> (a, b)))
make_pair = |x, y| || wrap_pair(x, y, 2)

expect make("a string long enough to live on the heap")()() == "a string long enough to live on the heap"
expect make(42.U64)()() == 42
expect make([1.U8, 2, 3])()() == [1, 2, 3]
expect make_pair("left side string that is heap allocated", 7.I32)()() == ("left side string that is heap allocated", 7)
expect make_pair(1.5.F64, ["x", "yy"])()() == (1.5, ["x", "yy"])
