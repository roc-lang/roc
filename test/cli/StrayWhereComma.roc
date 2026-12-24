# The stray comma before `->` in the where clause is a parse error that
# `roc test` reports, without crashing the compiler.
f : a -> a where [a.foo : a, -> a]
f = |x| x

g : U64 -> U64
g = |x| f(x)

expect g(4) == 4
