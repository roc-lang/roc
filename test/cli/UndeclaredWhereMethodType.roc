# The undeclared type in the where clause's method signature makes the
# annotation erroneous, which `roc test` reports without crashing the compiler.
f : a -> a where [a.foo : a -> Undeclared]
f = |x| x

g : U64 -> U64
g = |x| f(x)

expect g(4) == 4
