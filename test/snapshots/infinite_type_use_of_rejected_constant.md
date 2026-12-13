# META
~~~ini
description=A use of a top-level constant whose type the infinite-type check rejects gets a copy of the cycle, which is reported once, at the constant
type=snippet
~~~
# SOURCE
~~~roc
d = Dict.empty().update(1.I64, |value| value.ok_or(0))

n = d.len()
~~~
